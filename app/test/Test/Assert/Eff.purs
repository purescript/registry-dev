-- | Iris services backed by test fixtures and shared, mutable registry state.
module Registry.Test.Assert.Eff
  ( TestFailure(..)
  , emptyRegistryRead
  , emptyStorage
  , runBaseEffects
  , runRegistryMock
  , runPublishMock
  ) where

import Registry.App.Prelude

import Data.Array as Array
import Data.FunctorWithIndex (mapWithIndex)
import Data.Int as Int
import Data.Map as Map
import Data.Set as Set
import Data.String as String
import Dodo as Dodo
import Effect.Aff as Aff
import Effect.Class.Console as Console
import Effect.Now as Now
import Effect.Ref as Ref
import Iris.Effect (type (&), Environment, None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment ((&))
import Iris.Effect.Environment as Environment
import Node.Buffer as Buffer
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.App.API as API
import Registry.App.CLI.Git as Git
import Registry.App.Effect.Cache as Cache
import Registry.App.Effect.Log (Log(..))
import Registry.App.Effect.Pursuit (Pursuit(..))
import Registry.App.Effect.Registry (RegistryRead(..), RegistryWrite(..))
import Registry.App.Effect.Source (FetchError(..), Source(..))
import Registry.App.Effect.Storage (Storage(..))
import Registry.App.Effect.Storage as Storage
import Registry.App.Iris.Aff as Iris
import Registry.Foreign.FSExtra as FS.Extra
import Registry.ManifestIndex as ManifestIndex
import Registry.PackageName as PackageName
import Registry.Sha256 as Sha256
import Registry.Test.Utils as Utils
import Registry.Version as Version

runWith :: forall s a. Environment s -> Eff s String a -> Aff a
runWith services action = do
  result <- Iris.toAff $ Eff.provide services action
  either (Aff.throwError <<< Aff.error) pure result

runBaseEffects :: forall a. Eff Log String a -> Aff a
runBaseEffects = runWith (Environment.singleton (mempty :: Log))

runRegistryMock :: forall a. Ref (Map PackageName Metadata) -> Ref ManifestIndex -> Eff (Log & RegistryRead & RegistryWrite) String a -> Aff a
runRegistryMock metadata index action = do
  failurePlan <- liftEffect $ Ref.new []
  runWith ((mempty :: Log) & registryRead metadata index & registryWrite metadata index failurePlan) action

-- | Matching services consume failures from the front of the plan. Retries
-- | share the registry refs, stored tarballs and production build cache.
data TestFailure
  = FailStorageUploadAfterWrite
  | FailMetadataWrite
  | FailManifestWrite

derive instance Eq TestFailure

failIfPlanned :: Ref (Array TestFailure) -> TestFailure -> String -> Eff None String Unit
failIfPlanned plan expected message = do
  failures <- Eff.liftEffect $ Ref.read plan
  case Array.uncons failures of
    Just { head, tail } | head == expected -> do
      Eff.liftEffect $ Ref.write tail plan
      Eff.fail message
    _ -> pure unit

runPublishMock
  :: forall r a
   . { workdir :: FilePath
     , failurePlan :: Ref (Array TestFailure)
     , metadata :: Ref (Map PackageName Metadata)
     , index :: Ref ManifestIndex
     , storageDir :: FilePath
     , githubDir :: FilePath
     | r
     }
  -> Eff API.PublishServices String a
  -> Aff a
runPublishMock env action = do
  logs <- liftEffect $ Ref.new []
  let
    logger = Log \_ msg -> Eff.liftEffect $ Ref.modify_ (_ <> [ Dodo.print Dodo.plainText Dodo.twoSpaces msg ]) logs
    bucket = storage env.storageDir env.failurePlan
  compiler <- runWith (Environment.singleton logger) $ API.CompilerCache <$> Cache.fs env.workdir
  graph <- runWith (Environment.singleton logger) $ API.PursGraphCache <$> Cache.fs env.workdir
  let
    services = logger
      & registryRead env.metadata env.index
      & registryWrite env.metadata env.index env.failurePlan
      & bucket
      & Storage.downloads bucket
      & source env.githubDir
      & pursuit env.metadata
      & compiler
      & graph
  Aff.catchError (runWith services action) \err -> do
    recorded <- liftEffect $ Ref.read logs
    Console.error $ String.joinWith "\n" recorded
    Aff.throwError err

-- | Tests can override just the operations they expect to use.
emptyRegistryRead :: RegistryRead
emptyRegistryRead = RegistryRead
  { readManifest: \_ _ -> Eff.fail "Unexpected readManifest"
  , readAllManifests: Eff.fail "Unexpected readAllManifests"
  , readMetadata: \_ -> Eff.fail "Unexpected readMetadata"
  , readAllMetadata: Eff.fail "Unexpected readAllMetadata"
  , readLatestPackageSet: Eff.fail "Unexpected readLatestPackageSet"
  , readAllPackageSets: Eff.fail "Unexpected readAllPackageSets"
  }

emptyStorage :: Storage
emptyStorage = Storage
  { upload: \_ _ _ -> Eff.fail "Unexpected upload"
  , download: \_ _ _ _ -> Eff.fail "Unexpected download"
  , delete: \_ _ -> Eff.fail "Unexpected delete"
  , query: \_ -> Eff.fail "Unexpected query"
  }

registryRead :: Ref (Map PackageName Metadata) -> Ref ManifestIndex -> RegistryRead
registryRead metadata index = do
  let RegistryRead ops = emptyRegistryRead
  RegistryRead ops
    { readManifest = \name version -> ManifestIndex.lookup name version <$> Eff.liftEffect (Ref.read index)
    , readAllManifests = Eff.liftEffect (Ref.read index)
    , readMetadata = \name -> Map.lookup name <$> Eff.liftEffect (Ref.read metadata)
    , readAllMetadata = Eff.liftEffect (Ref.read metadata)
    }

registryWrite :: Ref (Map PackageName Metadata) -> Ref ManifestIndex -> Ref (Array TestFailure) -> RegistryWrite
registryWrite metadata index plan = RegistryWrite
  { writeManifest: \manifest -> do
      failIfPlanned plan FailManifestWrite "Injected manifest write failure."
      current <- Eff.liftEffect $ Ref.read index
      case ManifestIndex.insert ManifestIndex.ConsiderRanges manifest current of
        Left err -> Eff.fail $ "Failed to insert manifest:\n" <> Utils.unsafeStringify manifest <> " due to an error:\n" <> Utils.unsafeStringify err
        Right updated -> Eff.liftEffect $ Ref.write updated index
  , deleteManifest: \name version -> do
      current <- Eff.liftEffect $ Ref.read index
      case ManifestIndex.delete ManifestIndex.ConsiderRanges name version current of
        Left err -> Eff.fail $ "Failed to delete " <> formatPackageVersion name version <> ":\n" <> Utils.unsafeStringify err
        Right updated -> Eff.liftEffect $ Ref.write updated index
  , writeMetadata: \name value -> do
      failIfPlanned plan FailMetadataWrite "Injected metadata write failure."
      Eff.liftEffect $ Ref.modify_ (Map.insert name value) metadata
  , writePackageSet: \_ _ -> Eff.fail "Unexpected writePackageSet"
  , mirrorPackageSet: \_ -> Eff.fail "Unexpected mirrorPackageSet"
  }

-- | Treat every version in the shared metadata as published to Pursuit.
pursuit :: Ref (Map PackageName Metadata) -> Pursuit
pursuit metadata = Pursuit
  { publish: \_ -> pure unit
  , getPublishedVersions: \name -> do
      packages <- Eff.liftEffect $ Ref.read metadata
      pure $ fromMaybe Map.empty do
        Metadata { published } <- Map.lookup name packages
        pure $ mapWithIndex (\version _ -> "https://pursuit.purescript.org/purescript-" <> PackageName.print name <> "/" <> Version.print version) published
  }

storage :: FilePath -> Ref (Array TestFailure) -> Storage
storage directory plan = Storage
  { upload: \name version sourcePath -> do
      let destinationPath = tarball name version
      Iris.fromAff (Aff.attempt (FS.Aff.stat destinationPath)) >>= case _ of
        Right _ -> Eff.fail $ "Cannot upload " <> formatPackageVersion name version <> " because it already exists in storage at path " <> destinationPath
        Left _ -> do
          Iris.fromAff $ FS.Extra.copy { from: sourcePath, to: destinationPath, preserveTimestamps: true }
          failIfPlanned plan FailStorageUploadAfterWrite "Injected storage upload failure after writing the tarball."
  , download: \name version destinationPath integrity -> do
      let
        package = formatPackageVersion name version
        sourcePath = tarball name version
      buffer <- Iris.fromAff (Aff.attempt (FS.Aff.readFile sourcePath)) >>= case _ of
        Left _ -> Eff.fail $ "Cannot copy " <> sourcePath <> " because it does not exist in download directory."
        Right contents -> pure contents
      archiveSize <- Eff.liftEffect $ Buffer.size buffer
      when (Int.toNumber archiveSize /= integrity.bytes) do
        Eff.fail $ "Integrity check failed for " <> package <> ": size mismatch (got " <> show archiveSize <> ", expected " <> show integrity.bytes <> ")"
      archiveHash <- Eff.liftEffect $ Sha256.hashBuffer buffer
      when (archiveHash /= integrity.hash) do
        Eff.fail $ "Integrity check failed for " <> package <> ": hash mismatch (got " <> Sha256.print archiveHash <> ", expected " <> Sha256.print integrity.hash <> ")"
      Iris.fromAff $ FS.Aff.writeFile destinationPath buffer
  , delete: \name version -> do
      let sourcePath = tarball name version
      Iris.fromAff (Aff.attempt (FS.Aff.stat sourcePath)) >>= case _ of
        Left _ -> Eff.fail $ "Cannot delete " <> sourcePath <> " because it does not exist in download directory."
        Right _ -> Iris.fromAff $ FS.Extra.remove sourcePath
  , query: \name -> do
      paths <- Iris.fromAff $ FS.Aff.readdir directory
      let
        extractVersion =
          String.stripPrefix (String.Pattern (PackageName.print name <> "-"))
            >=> String.stripSuffix (String.Pattern ".tar.gz")
      pure $ Set.fromFoldable $ Array.mapMaybe (hush <<< Version.parse <=< extractVersion) paths
  }
  where
  tarball name version = Path.concat [ directory, PackageName.print name <> "-" <> Version.print version <> ".tar.gz" ]

source :: FilePath -> Source
source github = Source \destination location ref -> do
  now <- Eff.liftEffect Now.nowDateTime
  case location of
    Git _ -> Eff.fail GitHubOnly
    GitHub { subdir } | isJust subdir -> Eff.fail NoSubdir
    GitHub { owner, repo } -> do
      let
        name = stripPureScriptPrefix repo
        fixedRef = fromMaybe ref $ String.stripPrefix (String.Pattern "v") ref
        dirname = name <> "-" <> fixedRef
        localPath = Path.concat [ github, dirname ]
        destinationPath = Path.concat [ destination, dirname <> "-checkout" ]
      Iris.fromAff (Aff.attempt (FS.Aff.stat localPath)) >>= case _ of
        Left _ -> Eff.fail $ InaccessibleRepo { owner, repo }
        Right _ -> Iris.fromAff $ FS.Extra.copy { from: localPath, to: destinationPath, preserveTimestamps: true }
      case pursPublishMethod of
        LegacyPursPublish -> do
          -- Legacy 'purs publish' expects a clean Git repo checked out at the ref.
          Iris.fromAff $ FS.Aff.rm' (Path.concat [ destinationPath, ".git" ]) { recursive: true, force: true, maxRetries: 10, retryDelay: 1000 }
          Iris.fromAff $ FS.Aff.writeTextFile UTF8 (Path.concat [ destinationPath, ".gitignore" ]) "output"
          let exec args = Eff.mapError Fatal $ void (Git.withGit destinationPath args identity)
          exec [ "init" ]
          exec [ "config", "user.name", "test-user" ]
          exec [ "config", "user.email", "test-user@aol.com" ]
          exec [ "config", "commit.gpgSign", "false" ]
          exec [ "config", "tag.gpgSign", "false" ]
          exec [ "add", "." ]
          exec [ "commit", "-m", "Initial commit" ]
          exec [ "tag", "-m", ref, ref ]
        PursPublish -> Eff.fail $ Fatal "Tests are not set up for 'PursPublish' and must be fixed."
      pure { path: destinationPath, published: now }
