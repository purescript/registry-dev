module Test.Registry.App.Server.JobExecutor (spec) where

import Registry.App.Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Time.Duration (Minutes(..))
import Effect.Aff as Aff
import Effect.Exception as Exception
import Effect.Ref as Ref
import Iris.Effect (Environment, None)
import Iris.Effect.Deferred as Deferred
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment ((&))
import Iris.Effect.Time as Time
import Node.FS.Sync as FS
import Node.Path as Path
import Registry.API.V1 as V1
import Registry.App.API as API
import Registry.App.CLI.PursVersions as PursVersions
import Registry.App.Effect.Db as Db
import Registry.App.Effect.Registry (RegistryRead(..))
import Registry.App.Effect.Registry as Registry
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Temp as Temp
import Registry.App.SQLite as SQLite
import Registry.App.Server.JobExecutor as Jobs
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Tmp as Tmp
import Registry.ManifestIndex as ManifestIndex
import Registry.Test.Assert as Assert
import Registry.Test.Assert.Eff as Test.Eff
import Registry.Test.Utils as Utils
import Test.Registry.App.SQLite (withDatabaseAff)
import Test.Spec as Spec

spec :: Spec.Spec Unit
spec = do
  Spec.it "resumes scheduling after a reset and a failed snapshot without duplicating queued plans" $ withDatabaseAff \db -> Aff.bracket Tmp.mkTmpDir FS.Extra.remove \workdir -> do
    dhallTypes <- liftEffect $ Path.resolve [] "types"
    packages <- Test.Eff.runBaseEffects $ Registry.readAllMetadataFromDisk "app/fixtures/registry/metadata"
    manifests <- Test.Eff.runBaseEffects $ Registry.readManifestIndexFromDisk "app/fixtures/registry-index"
    let
      dependant = Utils.unsafeManifest "dependant" "1.0.0" [ Tuple "type-equality" ">=4.0.0 <5.0.0" ]
      Tuple dependantName info = Utils.unsafeMetadata "dependant" [ Tuple "1.0.0" [ "0.15.11" ] ]
    metadata <- liftEffect $ Ref.new $ Map.insert dependantName info packages
    index <- liftEffect $ Ref.new $ Utils.fromRight "Invalid test index" $ ManifestIndex.insert ManifestIndex.ConsiderRanges dependant manifests
    failurePlan <- liftEffect $ Ref.new []
    let
      env = { workdir, metadata, index, failurePlan, storageDir: workdir, githubDir: "app/fixtures/github-packages" }
      name = Utils.unsafePackageName "type-equality"
      version = Utils.unsafeVersion "4.0.1"
      compiler = Utils.unsafeVersion "0.15.10"
      payload = { name, version, ref: "v4.0.1", compiler: Just compiler, location: Nothing, resolutions: Just Map.empty }
      submit = liftEffect (SQLite.insertPublishJob db { payload }) >>= case _ of
        SQLite.PublishJobCreated id -> pure id
        _ -> Aff.throwError $ Aff.error "Expected a new publish job"
      run jobId modifyReads = Test.Eff.runPublishMock env do
        services <- Eff.capture :: Eff API.PublishServices String (Environment API.PublishServices)
        Eff.provide (services & Db.live db) do
          startedAt <- Eff.liftEffect nowUTC
          Db.startJob { jobId, startedAt }
          Eff.attempt $ Eff.local modifyReads $ Jobs.executePublishJob dhallTypes jobId payload
    jobId <- submit
    run jobId identity >>= Assert.shouldEqual (Right V1.AlreadyPublished)
    liftEffect (SQLite.selectNextMatrixJob db) >>= Assert.shouldEqual (Right Nothing)

    -- Simulate shutdown after the first plan was persisted but before finishJob.
    existing <- liftEffect $ SQLite.insertMatrixJob db
      { packageName: name, packageVersion: version, compilerVersion: Utils.unsafeVersion "0.15.12", payload: Map.empty }
    liftEffect (SQLite.resetIncompleteJobs db) >>= Assert.shouldEqual []
    let broken (RegistryRead ops) = RegistryRead ops { readAllMetadata = Eff.fail "metadata unavailable" }
    run jobId broken >>= Assert.shouldEqual (Left "metadata unavailable")
    finishedAt <- nowUTC
    liftEffect $ SQLite.finishJob db { jobId, finishedAt, success: false, disposition: Nothing, error: Nothing }
    retry <- submit
    run retry identity >>= Assert.shouldEqual (Right V1.AlreadyPublished)
    { failed, jobs } <- liftEffect $ SQLite.selectJobs db { since: bottom, until: top, order: V1.ASC, includeCompleted: false }
    failed `Assert.shouldEqual` []
    map (V1.jobInfo >>> _.jobId) jobs `Assert.shouldContain` existing
    let
      queued = Array.mapMaybe
        ( case _ of
            V1.MatrixJob job -> Just $ Tuple job.packageName job.compilerVersion
            _ -> Nothing
        )
        jobs
    compilers <- Test.Eff.runBaseEffects PursVersions.pursVersions
    let otherCompilers = Array.filter (_ /= compiler) (NonEmptyArray.toArray compilers)
    Array.sort queued `Assert.shouldEqual` Array.sort ([ Tuple dependantName compiler ] <> map (Tuple name) otherCompilers)

  Spec.it "reports both rejected jobs and defects without catching defects as typed errors" do
    let
      run :: Eff None String Unit -> Aff (Either String (Either String Unit))
      run job = Iris.toAff $ map (lmap _.message) $ Jobs.runTimedJob (Minutes 1.0) job
    failure <- run (Eff.fail "rejected")
    failure `Assert.shouldEqual` Right (Left "rejected")
    defect <- run $ Eff.catch (Eff.liftEffect (Exception.throw "defect")) (const (pure unit))
    defect `Assert.shouldEqual` Right (Left "defect")

  Spec.it "observes defects during timeout cleanup before returning" do
    let job = Eff.finally (Eff.liftEffect $ Exception.throw "cleanup failed") (Time.sleep 60_000)
    result <- Iris.toAff $ Jobs.runTimedJob (Minutes 0.001) job
    case result of
      Right (Left { code: V1.JobFailed, message: "cleanup failed" }) -> pure unit
      _ -> Assert.fail "Expected the cleanup failure instead of a timeout"

  Spec.it "waits for the interrupted job to release its work directory before returning a timeout" do
    path <- liftEffect $ Ref.new Nothing
    let
      job :: Eff None String Unit
      job = Temp.withTempDir \dir -> do
        Eff.liftEffect $ Ref.write (Just dir) path
        Time.sleep 60_000
    result <- Iris.toAff $ Jobs.runTimedJob (Minutes 0.001) job
    case result of
      Right (Left { code: V1.JobTimedOut }) -> pure unit
      _ -> Assert.fail "Expected job-timeout"
    exists <- liftEffect $ traverse FS.exists =<< Ref.read path
    exists `Assert.shouldEqual` Just false

  Spec.it "shutdown waits for cleanup and leaves the job unfinished for the next executor" do
    events <- liftEffect $ Ref.new []
    let
      record event = Eff.liftEffect $ Ref.modify_ (_ <> [ event ]) events

      shutdown :: Eff None String Unit
      shutdown = Eff.supervise do
        started <- Deferred.new
        let
          cleanup = Time.sleep 10 *> record "released"
          job = Eff.finally cleanup $ Deferred.complete started unit *> Time.sleep 60_000
        _ <- Eff.fork do
          _ <- Jobs.runTimedJob (Minutes 1.0) job
          record "finished"
        Deferred.await started
    result <- Iris.toAff shutdown
    result `Assert.shouldEqual` Right unit
    liftEffect (Ref.read events) >>= Assert.shouldEqual [ "released" ]
