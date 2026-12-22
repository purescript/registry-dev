module Registry.App.Server.JobExecutor
  ( runJobExecutor
  ) where

import Registry.App.Prelude hiding ((/))

import Control.Monad.Maybe.Trans (MaybeT(..), runMaybeT)
import Control.Parallel as Parallel
import Data.Array as Array
import Data.Int as Int
import Data.Map as Map
import Data.Time.Duration as Duration
import Effect.Aff as Aff
import Effect.Ref as Ref
import Iris.Effect (class Has, type (&))
import Iris.Effect.Assembly as Assembly
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Record as Record
import Registry.API.V1 (Job(..))
import Registry.API.V1 as V1
import Registry.App.API as API
import Registry.App.Effect.Db (Db)
import Registry.App.Effect.Db as Db
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Effect.Registry (RegistryRead)
import Registry.App.Effect.Registry as Registry
import Registry.App.Iris.Aff as Iris
import Registry.App.SQLite as SQLite
import Registry.App.Server.Env (ServerEnv, ServerServices)
import Registry.App.Server.Env as Env
import Registry.App.Server.MatrixBuilder (MatrixSolverResult)
import Registry.App.Server.MatrixBuilder as MatrixBuilder
import Registry.ManifestIndex as ManifestIndex
import Registry.PackageName as PackageName
import Registry.Version as Version

runJobExecutor :: ServerEnv -> Aff (Either Aff.Error Unit)
runJobExecutor env = run Nothing do
  Eff.liftEffect $ Ref.write Env.Initializing env.executorStatus
  Log.info "Starting Job Executor"
  -- Before starting the executor we check if we need to run a whole-registry
  -- compiler update: whenever a new compiler is published we need to see which
  -- packages are compatible with it; this is a responsibility of the MatrixBuilder,
  -- but it needs to be triggered to know there's a new version out.
  -- To do that, we ask PursVersions what the compilers are, then we look for
  -- the compatibility list of the latest `prelude` version. If the new compiler
  -- is missing, then we know that we have not attempted to check compatibility
  -- with it (since the latest `prelude` has to be compatible by definition),
  -- and we can enqueue a "compile everything" here, which will be the first
  -- thing that the JobExecutor picks up
  void $ MatrixBuilder.checkIfNewCompiler
    >>= traverse upgradeRegistryToNewCompiler

  -- Reset incomplete jobs. The DB tracks how many times each job has been reset.
  -- Returns job IDs that have been reset 3+ times (livelocked).
  livelockedJobIds <- Db.execute SQLite.resetIncompleteJobs
  unless (Array.null livelockedJobIds) do
    -- FIXME: Add proper alerting to trustees (webhook, email, etc.)
    for_ livelockedJobIds \jobId ->
      Log.error $ "LIVELOCK DETECTED: Job " <> unwrap jobId
        <> " has been reset 3+ times. This indicates a persistent failure "
        <> "that requires investigation."
    Log.error $ "Pausing job processing for 5 minutes to allow investigation..."
    Eff.liftEffect $ Ref.write Env.Paused env.executorStatus
    Iris.fromAff $ Aff.delay $ Duration.fromDuration $ Duration.Minutes 5.0

  loop
  where
  run :: forall a. Maybe V1.JobId -> Eff ServerServices String a -> Aff (Either Aff.Error a)
  run jobId action = Aff.attempt do
    result <- Iris.toAff $ Assembly.run (Env.services env jobId) $ Eff.catch action \err -> Log.error err *> Eff.fail err
    either (Aff.throwError <<< Aff.error) pure result

  loop = do
    maybeJob <- findNextAvailableJob
    Eff.liftEffect $ Ref.write Env.Operational env.executorStatus
    case maybeJob of
      Nothing -> do
        Iris.fromAff $ Aff.delay $ Duration.fromDuration $ Duration.Seconds 1.0
        loop

      Just job -> do
        now <- Eff.liftEffect nowUTC
        let
          jobId = (V1.jobInfo job).jobId

        Db.execute \db -> SQLite.startJob db { jobId, startedAt: now }

        -- We race the job execution against a timeout; if the timeout happens first,
        -- we kill the job and move on to the next one.
        jobResult <- Iris.fromAff do
          let execute = Just <$> run (Just jobId) (executeJob env.vars.resourceEnv.dhallTypes (API.getPacchettiBotti env.vars.publicKey) job)
          let delay = Duration.fromDuration (jobTimeout job)
          let timeout = Aff.delay delay $> Nothing
          Parallel.sequential $ Parallel.parallel execute <|> Parallel.parallel timeout

        outcome <- case jobResult of
          Nothing -> do
            now' <- Eff.liftEffect nowUTC
            let Duration.Minutes mins = jobTimeout job
            let message = "Job timed out after " <> show (Int.floor mins) <> " minutes."
            Db.execute \db -> SQLite.insertLogLine db { level: V1.Error, message, jobId, timestamp: now' }
            Log.error $ "Job " <> unwrap jobId <> " timed out."
            pure
              { success: false
              , disposition: Nothing
              , error: Just { code: V1.JobTimedOut, message }
              }

          Just (Left err) -> do
            let message = Aff.message err
            Log.warn $ "Job " <> unwrap jobId <> " failed:\n" <> message
            pure
              { success: false
              , disposition: Nothing
              , error: Just { code: V1.JobFailed, message }
              }

          Just (Right disposition) -> do
            Log.info $ "Job " <> unwrap jobId <> " succeeded."
            pure
              { success: true
              , disposition
              , error: Nothing
              }

        finishedAt <- Eff.liftEffect nowUTC
        Db.execute \db -> SQLite.finishJob db
          { jobId
          , finishedAt
          , success: outcome.success
          , disposition: outcome.disposition
          , error: outcome.error
          }
        loop

-- TODO: here we only get a single package for each operation, but really we should
-- have all of them and toposort them. There is something in ManifestIndex but not
-- sure that's what we need
findNextAvailableJob :: forall s. Has Db s => Eff s String (Maybe Job)
findNextAvailableJob = runMaybeT
  $ (PublishJob <<< Record.merge { logs: [], jobType: Proxy :: _ "publish" } <$> MaybeT (Db.query SQLite.selectNextPublishJob))
  <|> (UnpublishJob <<< Record.merge { logs: [], jobType: Proxy :: _ "unpublish" } <$> MaybeT (Db.query SQLite.selectNextUnpublishJob))
  <|> (TransferJob <<< Record.merge { logs: [], jobType: Proxy :: _ "transfer" } <$> MaybeT (Db.query SQLite.selectNextTransferJob))
  <|> (MatrixJob <<< Record.merge { logs: [], jobType: Proxy :: _ "matrix" } <$> MaybeT (Db.query SQLite.selectNextMatrixJob))
  <|> (PackageSetJob <<< Record.merge { logs: [], jobType: Proxy :: _ "packageset" } <$> MaybeT (Db.query SQLite.selectNextPackageSetJob))

jobTimeout :: Job -> Duration.Minutes
jobTimeout = case _ of
  MatrixJob _ -> Duration.Minutes 60.0
  PackageSetJob _ -> Duration.Minutes 90.0
  PublishJob _ -> Duration.Minutes 10.0
  TransferJob _ -> Duration.Minutes 10.0
  UnpublishJob _ -> Duration.Minutes 10.0

executeJob :: FilePath -> Owner -> Job -> Eff ServerServices String (Maybe V1.PublishJobDisposition)
executeJob dhallTypes owner = case _ of
  PublishJob { payload: payload@{ name } } -> do
    result <- API.publish dhallTypes payload
    for_ result.matrix \{ compiler, dependencies, version } -> do
      -- At this point this package has been verified with one compiler only.
      -- So we need to enqueue compilation jobs for (1) same package, all the other
      -- compilers, and (2) same compiler, all packages that depend on this one
      snapshot <- MatrixBuilder.readMatrixSnapshot
      let solverData = { compiler, name, version, dependencies, snapshot }
      void $ MatrixBuilder.solveForAllCompilers solverData enqueueMatrixJob
      void $ MatrixBuilder.solveDependantsForCompiler solverData enqueueMatrixJob
    pure $ Just result.disposition
  UnpublishJob { payload } -> API.authenticated owner payload $> Nothing
  TransferJob { payload } -> API.authenticated owner payload $> Nothing
  MatrixJob details@{ packageName, packageVersion } -> do
    -- After publishing a matrix job, we check if any dependents need to also have
    -- a job queued (for instance a new compiler version came out, we want to have
    -- packages trigger jobs for their dependents so it cascades through the registry)
    dependencies <- MatrixBuilder.runMatrixJob details

    snapshot <- MatrixBuilder.readMatrixSnapshot
    let solverData = { compiler: details.compilerVersion, name: packageName, version: packageVersion, dependencies, snapshot }
    void $ MatrixBuilder.solveDependantsForCompiler solverData enqueueMatrixJob
    pure Nothing
  PackageSetJob payload -> API.packageSetUpdate payload $> Nothing

enqueueMatrixJob :: forall s e. Has (Db & Log) s => MatrixSolverResult -> Eff s e Unit
enqueueMatrixJob { compiler, resolutions, name, version } = do
  Log.info $ "Enqueuing matrix job: compiler " <> Version.print compiler <> ", package " <> formatPackageVersion name version
  void $ Db.execute \db -> SQLite.insertMatrixJob db
    { payload: resolutions, compilerVersion: compiler, packageName: name, packageVersion: version }

upgradeRegistryToNewCompiler :: forall s. Has (Db & Log & RegistryRead) s => Version -> Eff s String Unit
upgradeRegistryToNewCompiler newCompilerVersion = do
  Log.info $ "New compiler found: " <> Version.print newCompilerVersion
  Log.info "Starting upgrade of the whole registry to the new compiler..."
  allManifests <- Registry.readAllManifests
  for_ (ManifestIndex.toArray allManifests) \(Manifest manifest) -> do
    -- Note: we enqueue compilation jobs only for packages with no dependencies,
    -- because from them we should be able to reach the whole of the registry,
    -- as they complete new jobs for their dependants will be queued up.
    when (Map.isEmpty manifest.dependencies) do
      Log.info $ Array.fold
        [ "Enqueuing matrix job for new compiler "
        , Version.print newCompilerVersion
        , ", package "
        , PackageName.print manifest.name
        , "@"
        , Version.print manifest.version
        ]
      void $ Db.execute \db -> SQLite.insertMatrixJob db
        { payload: Map.empty
        , compilerVersion: newCompilerVersion
        , packageName: manifest.name
        , packageVersion: manifest.version
        }
