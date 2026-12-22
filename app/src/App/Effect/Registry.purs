-- | Read and write metadata, manifests and package sets in local Git checkouts.
module Registry.App.Effect.Registry
  ( RegistryRead(..)
  , RegistryWrite(..)
  , readManifest
  , readManifestSnapshot
  , readAllManifests
  , readMetadata
  , readAllMetadata
  , readLatestPackageSet
  , writeManifest
  , deleteManifest
  , writeMetadata
  , writePackageSet
  , mirrorPackageSet
  , RegistryEnv
  , WriteMode(..)
  , Repos
  , defaultRepos
  , Debouncer
  , newDebouncer
  , CacheRef
  , newCacheRef
  , liveRead
  , liveWrite
  , RepoKey(..)
  , CommitKey(..)
  , commitKeyToPaths
  , commitKeyToRepoKey
  , repoAddress
  , repoPath
  , pull
  , appendJobIdToCommitMessage
  , readManifestIndexFromDisk
  , readAllMetadataFromDisk
  , listPackageSetVersions
  ) where

import Registry.App.Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Codec.JSON as CJ
import Data.DateTime (DateTime)
import Data.DateTime as DateTime
import Data.Map as Map
import Data.Set as Set
import Data.Set.NonEmpty as NonEmptySet
import Data.String as String
import Data.Time.Duration as Duration
import Effect.Aff as Aff
import Effect.Ref as Ref
import Iris.Effect (class Has, type (&), None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Fiber as Fiber
import JSON as JSON
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.API.V1 (JobId)
import Registry.App.CLI.Git (GitResult)
import Registry.App.CLI.Git as Git
import Registry.App.Effect.Cache (Family)
import Registry.App.Effect.Cache as Cache
import Registry.App.Effect.GitHub (GitHub)
import Registry.App.Effect.GitHub as GitHub
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris
import Registry.App.Legacy.PackageSet (PscTag(..))
import Registry.App.Legacy.PackageSet as Legacy.PackageSet
import Registry.App.Legacy.Types (legacyPackageSetCodec)
import Registry.App.ManifestSnapshot (ManifestSnapshot)
import Registry.App.ManifestSnapshot as ManifestSnapshot
import Registry.Constants as Constants
import Registry.Foreign.FastGlob as FastGlob
import Registry.Foreign.Octokit (Address)
import Registry.Foreign.Octokit as Octokit
import Registry.Internal.Codec as Internal.Codec
import Registry.Manifest as Manifest
import Registry.ManifestIndex as ManifestIndex
import Registry.Metadata as Metadata
import Registry.PackageName as PackageName
import Registry.PackageSet as PackageSet
import Registry.Range as Range
import Registry.Version as Version
import Safe.Coerce (coerce)

newtype RegistryRead = RegistryRead
  { readManifest :: PackageName -> Version -> Eff None String (Maybe Manifest)
  , readManifestSnapshot :: Eff None String ManifestSnapshot
  , readMetadata :: PackageName -> Eff None String (Maybe Metadata)
  , readAllMetadata :: Eff None String (Map PackageName Metadata)
  , readLatestPackageSet :: Eff None String (Maybe PackageSet)
  }

newtype RegistryWrite = RegistryWrite
  { writeManifest :: Manifest -> Eff None String Unit
  , deleteManifest :: PackageName -> Version -> Eff None String Unit
  , writeMetadata :: PackageName -> Metadata -> Eff None String Unit
  , writePackageSet :: PackageSet -> String -> Eff None String Unit
  , mirrorPackageSet :: PackageSet -> Eff None String Unit
  }

-- | Read a manifest from the manifest index
readManifest :: forall s. Has RegistryRead s => PackageName -> Version -> Eff s String (Maybe Manifest)
readManifest name version = Eff.call \(RegistryRead ops) -> ops.readManifest name version

-- | Write a manifest to the manifest index
writeManifest :: forall s. Has RegistryWrite s => Manifest -> Eff s String Unit
writeManifest manifest = Eff.call \(RegistryWrite ops) -> ops.writeManifest manifest

-- | Delete a manifest from the manifest index
deleteManifest :: forall s. Has RegistryWrite s => PackageName -> Version -> Eff s String Unit
deleteManifest name version = Eff.call \(RegistryWrite ops) -> ops.deleteManifest name version

-- | Read the entire manifest index
readAllManifests :: forall s. Has RegistryRead s => Eff s String ManifestIndex
readAllManifests = ManifestSnapshot.index <$> readManifestSnapshot

readManifestSnapshot :: forall s. Has RegistryRead s => Eff s String ManifestSnapshot
readManifestSnapshot = Eff.call \(RegistryRead ops) -> ops.readManifestSnapshot

-- | Read the registry metadata for a package
readMetadata :: forall s. Has RegistryRead s => PackageName -> Eff s String (Maybe Metadata)
readMetadata name = Eff.call \(RegistryRead ops) -> ops.readMetadata name

-- | Write the registry metadata for a package
writeMetadata :: forall s. Has RegistryWrite s => PackageName -> Metadata -> Eff s String Unit
writeMetadata name metadata = Eff.call \(RegistryWrite ops) -> ops.writeMetadata name metadata

-- | Read the registry metadata for all packages
readAllMetadata :: forall s. Has RegistryRead s => Eff s String (Map PackageName Metadata)
readAllMetadata = Eff.call \(RegistryRead ops) -> ops.readAllMetadata

-- | Read the latest package set from the registry
readLatestPackageSet :: forall s. Has RegistryRead s => Eff s String (Maybe PackageSet)
readLatestPackageSet = Eff.call \(RegistryRead ops) -> ops.readLatestPackageSet

-- | Write a package set to the registry
writePackageSet :: forall s. Has RegistryWrite s => PackageSet -> String -> Eff s String Unit
writePackageSet set message = Eff.call \(RegistryWrite ops) -> ops.writePackageSet set message

-- | Mirror a package set to the legacy package-sets repo
mirrorPackageSet :: forall s. Has RegistryWrite s => PackageSet -> Eff s String Unit
mirrorPackageSet set = Eff.call \(RegistryWrite ops) -> ops.mirrorPackageSet set

-- | The read and write services share complete snapshots of the two checkouts.
newtype CacheRef = CacheRef
  ( Family
      ( allManifests :: Maybe ManifestSnapshot
      , allMetadata :: Maybe (Map PackageName Metadata)
      )
  )

newCacheRef :: forall m. MonadEffect m => m CacheRef
newCacheRef = CacheRef <$> Cache.family { allManifests: Nothing, allMetadata: Nothing }

manifestsKey :: Proxy "allManifests"
manifestsKey = Proxy

metadataKey :: Proxy "allMetadata"
metadataKey = Proxy

-- A single entry can update a full snapshot, but must never seed one.
cacheMetadataEntry :: forall s e. CacheRef -> PackageName -> Metadata -> Eff s e Unit
cacheMetadataEntry (CacheRef cache) name metadata =
  Eff.liftEffect $ Cache.alter cache metadataKey (map (Map.insert name metadata))

-- | A legend for repositories that can be fetched and committed to.
data RepoKey
  = RegistryRepo
  | ManifestIndexRepo
  | LegacyPackageSetsRepo

-- | A legend for values that can be committed. We know where each kind of value
-- | ought to exist, so we can create a correct path for any given type ourselves.
data CommitKey
  = CommitManifestEntry PackageName
  | CommitMetadataEntry PackageName
  | CommitManifestIndex
  | CommitMetadataIndex
  | CommitPackageSet Version
  | CommitLegacyPackageSets (Array FilePath)

-- | Get the pattern representing the paths that should be committed for each
-- | commit key, relative to the root of the repository. Suitable to be passed
-- | to a git 'add' command executed in the checkout.
commitKeyToPaths :: CommitKey -> Array String.Pattern
commitKeyToPaths = coerce <<< case _ of
  CommitManifestEntry name ->
    [ ManifestIndex.packageEntryFilePath name ]
  CommitMetadataEntry name ->
    [ Path.concat [ Constants.metadataDirectory, PackageName.print name <> ".json" ] ]
  CommitManifestIndex ->
    [ "." ]
  CommitMetadataIndex ->
    [ Constants.metadataDirectory <> Path.sep <> "*.json" ]
  CommitPackageSet version ->
    [ Path.concat [ Constants.packageSetsDirectory, Version.print version <> ".json" ] ]
  CommitLegacyPackageSets paths ->
    paths

commitKeyToRepoKey :: CommitKey -> RepoKey
commitKeyToRepoKey = case _ of
  CommitManifestEntry _ -> ManifestIndexRepo
  CommitMetadataEntry _ -> RegistryRepo
  CommitManifestIndex -> ManifestIndexRepo
  CommitMetadataIndex -> RegistryRepo
  CommitPackageSet _ -> RegistryRepo
  CommitLegacyPackageSets _ -> LegacyPackageSetsRepo

data WriteMode = ReadOnly | CommitAs Git.Committer

derive instance Eq WriteMode

type RegistryEnv =
  { jobId :: Maybe JobId
  , repos :: Repos
  , workdir :: FilePath
  , pull :: Git.PullMode
  , write :: WriteMode
  , debouncer :: Debouncer
  , cacheRef :: CacheRef
  }

type Debouncer = Ref (Map FilePath DateTime)

newDebouncer :: forall m. MonadEffect m => m Debouncer
newDebouncer = liftEffect $ Ref.new Map.empty

type Repos =
  { registry :: Address
  , manifestIndex :: Address
  , legacyPackageSets :: Address
  }

-- | The default repos to use with the Registry effect handler
defaultRepos :: Repos
defaultRepos =
  { registry: Constants.registry
  , manifestIndex: Constants.manifestIndex
  , legacyPackageSets: Legacy.PackageSet.legacyPackageSetsRepo
  }

-- | Get the upstream address associated with a repository key.
repoAddress :: RegistryEnv -> RepoKey -> Address
repoAddress env = case _ of
  RegistryRepo -> env.repos.registry
  ManifestIndexRepo -> env.repos.manifestIndex
  LegacyPackageSetsRepo -> env.repos.legacyPackageSets

-- | Get the local path for the checkout associated with a repository key.
repoPath :: RegistryEnv -> RepoKey -> FilePath
repoPath env = case _ of
  RegistryRepo -> Path.concat [ env.workdir, "registry" ]
  ManifestIndexRepo -> Path.concat [ env.workdir, "registry-index" ]
  LegacyPackageSetsRepo -> Path.concat [ env.workdir, "package-sets" ]

-- | Get the repository at the given key, recording whether the pull or clone
-- | had any effect (ie. if the repo was already up-to-date).
pull :: forall s. Has Log s => RegistryEnv -> RepoKey -> Eff s String GitResult
pull env repoKey = do
  let path = repoPath env repoKey
  exists <- isRight <$> Iris.fromAff (Aff.attempt (FS.Aff.stat path))
  now <- Eff.liftEffect nowUTC
  lastPull <- Map.lookup path <$> Eff.liftEffect (Ref.read env.debouncer)
  case lastPull of
    Just prev | exists && DateTime.diff now prev <= Duration.Minutes 1.0 -> pure Git.NoChange
    _ -> Eff.bracketExit (pure unit) (\_ exit -> Eff.liftEffect $ afterPull path exit) (\_ -> fetchLatest path exists)
  where
  -- A sibling can fail after Git updates the checkout but before we read it.
  -- Invalidate the old snapshot even if the next pull reports no changes.
  afterPull path exit = do
    let CacheRef cache = env.cacheRef
    case exit of
      Fiber.Succeeded Git.NoChange -> pure unit
      _ -> case repoKey of
        RegistryRepo -> Cache.alter cache metadataKey (const Nothing)
        ManifestIndexRepo -> Cache.alter cache manifestsKey (const Nothing)
        LegacyPackageSetsRepo -> pure unit
    case exit of
      Fiber.Succeeded _ -> do
        now <- nowUTC
        Ref.modify_ (Map.insert path now) env.debouncer
      _ -> Ref.modify_ (Map.delete path) env.debouncer

  fetchLatest path exists = do
    let address = repoAddress env repoKey
    Log.debug $ "Fetching repo at path " <> path
    if exists then do
      Log.debug $ "Found repo at path " <> path <> ", pulling latest."
      Git.gitPull { address, pullMode: env.pull } path
    else do
      let formatted = address.owner <> "/" <> address.repo
      let url = "https://github.com/" <> formatted <> ".git"
      Log.debug $ "Didn't find " <> formatted <> " locally, cloning..."
      Iris.fromAff (Git.gitCLI [ "clone", url, path ] Nothing) >>= case _ of
        Left err -> do
          Log.error $ "Failed to git clone repo " <> url <> " due to a git error: " <> err
          Eff.fail $ "Could not read the repository at " <> formatted
        Right _ -> pure Git.Changed

pullRegistry :: forall s. Has Log s => RegistryEnv -> String -> Eff s String GitResult
pullRegistry env resource = Eff.mapError
  (append ("Could not read " <> resource <> " because the registry repo could not be checked: "))
  (pull env RegistryRepo)

-- | Read from the registry and registry-index checkouts, refreshing the shared
-- | in-memory cache when a pull changes their contents.
liveRead :: forall s e. Has Log s => RegistryEnv -> Eff s e RegistryRead
liveRead env = do
  services <- Eff.capture @Log
  pure $ RegistryRead
    { readManifest: \name version -> Eff.provide services (loadManifest name version)
    , readManifestSnapshot: Eff.provide services loadManifests
    , readMetadata: \name -> Eff.provide services (loadMetadata name)
    , readAllMetadata: Eff.provide services loadAllMetadata
    , readLatestPackageSet: Eff.provide services loadLatestPackageSet
    }
  where
  CacheRef cache = env.cacheRef

  loadManifest name version = do
    let formatted = formatPackageVersion name version
    index <- ManifestSnapshot.index <$> loadManifests
    let manifest = ManifestIndex.lookup name version index
    when (isNothing manifest) do
      Log.debug $ "Did not find manifest for " <> formatted <> " in memory cache or local registry repo checkout."
    pure manifest

  loadManifests = do
    let
      refreshIndex = do
        let indexPath = repoPath env ManifestIndexRepo
        snapshot <- readManifestIndexFromDisk indexPath >>= Eff.liftEffect <<< ManifestSnapshot.fromIndex
        Cache.put cache manifestsKey snapshot
        pure snapshot

    result <- Eff.mapError (append "Could not read manifests because the manifest index repo could not be checked: ") (pull env ManifestIndexRepo)
    case result of
      Git.NoChange -> Cache.get cache manifestsKey >>= case _ of
        Nothing -> do
          Log.info "No cached manifest index, reading from disk..."
          refreshIndex
        Just cached -> pure cached
      Git.Changed -> do
        Log.info "Manifest index has changed, replacing cache..."
        refreshIndex

  loadMetadata name = do
    let printedName = PackageName.print name
    let dir = repoPath env RegistryRepo

    let
      path = Path.concat [ dir, Constants.metadataDirectory, printedName <> ".json" ]

      -- Attempt to read and decode the metadata file from the local checkout.
      readMetadataFromDisk = do
        Log.debug $ "Reading metadata for " <> printedName <> " from disk because it is not available in cache."
        Iris.fromAff (Aff.attempt (FS.Aff.readTextFile UTF8 path)) >>= case _ of
          Left fsError -> do
            Log.debug $ "Could not find metadata file for package " <> printedName <> ": " <> Aff.message fsError
            pure Nothing
          Right contents -> case JSON.parse contents of
            Left jsonError ->
              Eff.fail $ Array.fold
                [ "Found metadata file for " <> printedName <> " at path " <> path
                , ", but the file is not valid JSON: " <> jsonError
                , "\narising from contents:\n" <> contents
                ]
            Right parsed -> case CJ.decode Metadata.codec parsed of
              Left decodeError -> do
                Eff.fail $ Array.fold
                  [ "Found metadata file for " <> printedName <> " at path " <> path
                  , ", but could not decode the JSON" <> CJ.DecodeError.print decodeError
                  , "\narising from contents:\n" <> contents
                  ]
              Right metadata -> do
                Log.debug $ "Successfully read metadata for " <> printedName <> " from path " <> path
                pure (Just metadata)

    pullRegistry env "metadata" >>= case _ of
      Git.NoChange -> do
        snapshot <- Cache.get cache metadataKey
        case snapshot of
          Nothing -> readMetadataFromDisk
          Just allMetadata -> case Map.lookup name allMetadata of
            Nothing -> do
              Log.debug $ "Did not find " <> printedName <> " in memory cache, trying local registry checkout..."
              readMetadataFromDisk >>= case _ of
                Nothing -> do
                  Log.debug $ "Did not find " <> printedName <> " in memory cache or local registry repo checkout."
                  pure Nothing
                Just metadata -> do
                  Log.debug $ "Read metadata for " <> printedName <> " from path " <> path
                  Log.debug $ "Updating metadata cache to insert entry."
                  cacheMetadataEntry env.cacheRef name metadata
                  pure $ Just metadata

            Just cached ->
              pure $ Just cached

      Git.Changed -> do
        Log.info "Registry repo has changed, clearing metadata cache..."
        readMetadataFromDisk

  loadAllMetadata = do
    let
      refreshMetadata = do
        let dir = repoPath env RegistryRepo
        let metadataDir = Path.concat [ dir, Constants.metadataDirectory ]
        Log.info $ "Reading metadata for all packages from directory " <> metadataDir
        allMetadata <- readAllMetadataFromDisk metadataDir
        Cache.put cache metadataKey allMetadata
        pure allMetadata

    pullRegistry env "metadata" >>= case _ of
      Git.NoChange -> Cache.get cache metadataKey >>= case _ of
        Nothing -> do
          Log.info "No cached metadata map, reading from disk..."
          refreshMetadata
        Just cached -> pure cached
      Git.Changed -> do
        Log.info "Registry repo has changed, replacing metadata cache..."
        refreshMetadata

  loadLatestPackageSet = do
    _ <- pullRegistry env "package sets"
    let dir = repoPath env RegistryRepo
    let packageSetsDir = Path.concat [ dir, Constants.packageSetsDirectory ]
    Log.info $ "Reading latest package set from directory " <> packageSetsDir
    versions <- listPackageSetVersions packageSetsDir
    case Array.last (Array.sort versions) of
      Nothing ->
        Eff.fail $ "Could not read latest package set because no package sets exist in local directory " <> packageSetsDir
      Just version -> do
        let printed = Version.print version
        let path = Path.concat [ packageSetsDir, printed <> ".json" ]
        Iris.fromAff (readJsonFile PackageSet.codec path) >>= case _ of
          Left error ->
            Eff.fail $ "Could not read package set " <> printed <> " from local path " <> path <> ": " <> error
          Right set -> do
            Log.debug $ "Successfully read package set " <> printed
            pure $ Just set

data RemovalState = CleanIndex | PendingCommit | PendingPush

-- | Write resources to disk and optionally commit and push to the upstream.
liveWrite :: forall s e. Has (RegistryRead & GitHub & Log) s => RegistryEnv -> Eff s e RegistryWrite
liveWrite env = do
  services <- Eff.capture @(RegistryRead & GitHub & Log)
  pure $ RegistryWrite
    { writeManifest: \manifest -> Eff.provide services (saveManifest manifest)
    , deleteManifest: \name version -> Eff.provide services (removeManifest name version)
    , writeMetadata: \name metadata -> Eff.provide services (saveMetadata name metadata)
    , writePackageSet: \set message -> Eff.provide services (savePackageSet set message)
    , mirrorPackageSet: \set -> Eff.provide services (mirrorLegacyPackageSet set)
    }
  where
  CacheRef cache = env.cacheRef

  saveManifest manifest@(Manifest { name, version }) = do
    let formatted = formatPackageVersion name version
    Log.info $ "Writing manifest for " <> formatted <> ":\n" <> printJson Manifest.codec manifest
    index <- readAllManifests
    case ManifestIndex.insert ManifestIndex.ConsiderRanges manifest index of
      Left error ->
        Eff.fail $ Array.fold
          [ "Can't insert " <> formatted <> " into manifest index because it has unsatisfied dependencies:"
          , printJson (Internal.Codec.packageMap Range.codec) error
          ]
      Right updated -> do
        result <- writeCommitPush "Failed to write and commit manifest: " (CommitManifestEntry name) \indexPath -> do
          Iris.fromAff (ManifestIndex.insertIntoEntryFile indexPath manifest) >>= case _ of
            Left error -> Eff.fail $ "Could not insert manifest for " <> formatted <> " into its entry file in WriteManifest: " <> error
            Right _ -> pure $ "Update manifest for " <> formatted
        case result of
          Git.NoChange -> Log.info "Did not commit manifest because it did not change."
          Git.Changed -> Log.info "Wrote and committed manifest."
        Eff.liftEffect (ManifestSnapshot.fromIndex updated) >>= Cache.put cache manifestsKey

  removeManifest name version = do
    let formatted = formatPackageVersion name version
    Log.info $ "Deleting manifest for " <> formatted
    -- A different job may have removed a dependant locally without committing
    -- it. Never validate against that tree or include its staged edits in ours.
    state <- case env.write of
      ReadOnly -> pure CleanIndex
      CommitAs _ -> do
        _ <- pull (env { pull = Git.OnlyClean }) ManifestIndexRepo
        checkPendingRemoval name version
    -- A failed commit or push can leave the checkout ahead of our cache.
    Cache.delete cache manifestsKey
    index <- readAllManifests
    -- On a resumed unpublish the entry file may be gone, or its only
    -- remaining version may be a different release.
    case state, ManifestIndex.lookup name version index of
      PendingCommit, Nothing -> do
        -- git add cannot name a file whose deletion is already staged.
        let path = ManifestIndex.packageEntryFilePath name
        void $ Git.withGit (repoPath env ManifestIndexRepo) [ "restore", "--staged", "--", path ] identity
        void $ commit (CommitManifestEntry name) ("Remove manifest entry for " <> formatted)
        void $ push ManifestIndexRepo
      PendingPush, Nothing -> void $ push ManifestIndexRepo
      CleanIndex, Nothing -> pure unit
      CleanIndex, Just _ -> case ManifestIndex.delete ManifestIndex.ConsiderRanges name version index of
        Left error ->
          Eff.fail $ Array.fold
            [ "Can't delete " <> formatted <> " from manifest index because it would produce unsatisfied dependencies:"
            , printJson (Internal.Codec.packageMap (Internal.Codec.versionMap (Internal.Codec.packageMap Range.codec))) error
            ]
        Right updated -> do
          commitResult <- writeCommitPush "Failed to delete and commit manifest: " (CommitManifestEntry name) \indexPath -> do
            Iris.fromAff (ManifestIndex.removeFromEntryFile indexPath name version) >>= case _ of
              Left error -> Eff.fail $ "Could not remove manifest for " <> formatted <> " from its entry file in DeleteManifest: " <> error
              Right _ -> pure $ "Remove manifest entry for " <> formatted
          case commitResult of
            Git.NoChange -> Log.info "Did not commit manifest because it already didn't exist."
            Git.Changed -> Log.info "Wrote and committed manifest."
          Eff.liftEffect (ManifestSnapshot.fromIndex updated) >>= Cache.put cache manifestsKey
      _, Just _ -> Eff.fail $ "The manifest index changed while resuming removal of " <> formatted

  checkPendingRemoval name version = do
    let
      dir = repoPath env ManifestIndexRepo
      path = ManifestIndex.packageEntryFilePath name
      formatted = formatPackageVersion name version
      git args = Git.withGit dir args (append ("Could not verify removal of " <> formatted <> ": "))
      unrelated = "Cannot remove " <> formatted <> " with unrelated local changes."
      verify state = do
        changed <- git [ "diff", "--name-status", "--no-renames", "@{upstream}" ]
        unless (changed == "D\t" <> path || changed == "M\t" <> path) $ Eff.fail unrelated
        upstream <- git [ "show", "@{upstream}:" <> path ]
        entries <- either Eff.fail pure (ManifestIndex.parseEntry upstream)
        let removed (Manifest m) = m.name == name && m.version == version
        unless (any removed entries) $ Eff.fail unrelated
        case NonEmptySet.fromFoldable (NonEmptyArray.filter (not <<< removed) entries) of
          Nothing -> unless (changed == "D\t" <> path) $ Eff.fail unrelated
          Just remaining -> do
            summary <- git [ "diff", "--summary", "@{upstream}" ]
            unless (String.null summary) $ Eff.fail unrelated
            local <- Iris.fromAff $ FS.Aff.readTextFile UTF8 (Path.concat [ dir, path ])
            unless (local == ManifestIndex.printEntry remaining) $ Eff.fail unrelated
        pure state
    { status, dirty } <- Git.gitStatus dir
    case status, map NonEmptyArray.toArray dirty of
      Git.Current, Nothing -> pure CleanIndex
      Git.Current, Just [ line ] | Array.elem line (map (_ <> path) [ " D ", "D  ", " M ", "M  " ]) -> verify PendingCommit
      Git.Ahead 1, Nothing -> verify PendingPush
      Git.Behind _, _ -> Eff.fail $ "Cannot remove " <> formatted <> " before pulling the latest manifest index."
      _, _ -> Eff.fail unrelated

  saveMetadata name metadata = do
    let printedName = PackageName.print name
    Log.info $ "Writing metadata for " <> printedName
    Log.debug $ printJson Metadata.codec metadata
    commitResult <- writeCommitPush "Failed to write and commit metadata: " (CommitMetadataEntry name) \dir -> do
      let path = Path.concat [ dir, Constants.metadataDirectory, printedName <> ".json" ]
      Iris.fromAff (Aff.attempt (writeJsonFile Metadata.codec path metadata)) >>= case _ of
        Left fsError -> Eff.fail $ "Failed to write metadata for " <> printedName <> " to path " <> path <> " do to an fs error: " <> Aff.message fsError
        Right _ -> pure $ "Update metadata for " <> printedName
    case commitResult of
      Git.NoChange -> Log.info "Did not commit metadata because it was unchanged."
      Git.Changed -> Log.info "Wrote and committed metadata."
    cacheMetadataEntry env.cacheRef name metadata

  savePackageSet set@(PackageSet { version }) message = do
    _ <- pullRegistry env "package sets"
    let name = Version.print version
    Log.info $ "Writing package set " <> name
    commitResult <- writeCommitPush "Failed to write and commit package set: " (CommitPackageSet version) \dir -> do
      let path = Path.concat [ dir, Constants.packageSetsDirectory, name <> ".json" ]
      Iris.fromAff (Aff.attempt (writeJsonFile PackageSet.codec path set)) >>= case _ of
        Left fsError -> Eff.fail $ "Failed to write package set " <> name <> " to path " <> path <> " do to an fs error: " <> Aff.message fsError
        Right _ -> pure message
    case commitResult of
      Git.NoChange -> Log.info "Did not commit package set because it was unchanged."
      Git.Changed -> Log.info "Wrote and committed package set."

  -- https://github.com/purescript/package-sets/blob/psc-0.15.4-20220829/release.sh
  -- https://github.com/purescript/package-sets/blob/psc-0.15.4-20220829/update-latest-compatible-sets.sh
  mirrorLegacyPackageSet set@(PackageSet { version }) = do
    let name = Version.print version
    Log.info $ "Mirroring legacy package set " <> name <> " to the legacy package sets repo"

    manifests <- readAllManifests

    Log.debug $ "Converting package set..."
    converted <- case Legacy.PackageSet.convertPackageSet manifests set of
      Left error -> Eff.fail $ "Failed to convert package set " <> name <> " to a legacy package set: " <> error
      Right converted -> pure converted

    let printedTag = Legacy.PackageSet.printPscTag converted.tag
    let legacyRepo = repoAddress env LegacyPackageSetsRepo

    packageSetsTags <- Eff.attempt (GitHub.listTags legacyRepo) >>= case _ of
      Left githubError ->
        Eff.fail $ Array.fold
          [ "Could not mirror package set " <> name
          , " because fetching tags from the legacy package-sets repo ("
          , legacyRepo.owner <> "/" <> legacyRepo.repo
          , ") failed: " <> Octokit.printGitHubError githubError
          ]
      Right tags -> pure $ Set.fromFoldable $ map _.name tags

    when (Set.member printedTag packageSetsTags) do
      Eff.fail $ "Could not mirror package set " <> name <> " because the tag " <> printedTag <> " already exists."

    -- We need to write three files to the package sets repository:
    --
    -- * latest-compatible-sets.json
    --   stores a mapping of compiler versions to their highest compatible tag
    --
    -- * packages.json
    --   stores the JSON representation of the latest package set
    --
    -- * src/packages.dhall
    --   stores the Dhall representation of the latest package set
    let latestSetsPath = "latest-compatible-sets.json"
    let packagesJsonPath = "packages.json"
    let dhallPath = Path.concat [ "src", "packages.dhall" ]
    let files = [ latestSetsPath, packagesJsonPath, dhallPath ]
    let compilerKey = (un PscTag converted.tag).compiler

    commitFilesResult <- writeCommitPush "Failed to commit to legacy registry:" (CommitLegacyPackageSets files) \legacyPath -> do
      latestCompatibleSets <- do
        latestSets <- Iris.fromAff (readJsonFile Legacy.PackageSet.latestCompatibleSetsCodec (Path.concat [ legacyPath, latestSetsPath ])) >>= case _ of
          Left err -> Eff.fail $ "Could not mirror package set because reading the latest compatible sets file from " <> latestSetsPath <> " failed: " <> err
          Right parsed -> pure parsed

        case Map.lookup compilerKey latestSets of
          Just existingTag | existingTag == converted.tag -> do
            Log.warn $ "Not updating latest-compatible-sets.json because the tag " <> printedTag <> " already exists."
            pure latestSets
          Just existingTag | existingTag > converted.tag -> do
            Log.warn $ Array.fold
              [ "Not updating latest-compatible-sets.json because an existing tag ("
              , Legacy.PackageSet.printPscTag existingTag
              , ") is higher than the tag we are pushing ("
              , Legacy.PackageSet.printPscTag converted.tag
              , ")."
              ]
            pure latestSets
          _ ->
            pure $ Map.insert compilerKey converted.tag latestSets

      -- Next we need to write the files that will be pushed to the package-sets repo
      Log.debug $ "Writing " <> dhallPath
      let fullDhallPath = Path.concat [ legacyPath, dhallPath ]
      Iris.fromAff $ FS.Aff.writeTextFile UTF8 fullDhallPath (Legacy.PackageSet.printDhall converted.packageSet <> "\n")

      Log.debug $ "Writing " <> packagesJsonPath
      let fullPackagesJsonPath = Path.concat [ legacyPath, packagesJsonPath ]
      Iris.fromAff $ writeJsonFile legacyPackageSetCodec fullPackagesJsonPath converted.packageSet

      Log.debug $ "Writing " <> latestSetsPath
      let fullLatestSetsPath = Path.concat [ legacyPath, latestSetsPath ]
      Iris.fromAff $ writeJsonFile Legacy.PackageSet.latestCompatibleSetsCodec fullLatestSetsPath latestCompatibleSets

      pure $ "Update to the " <> name <> " package set."

    case commitFilesResult of
      Git.NoChange -> Log.info "Did not commit legacy registry files because nothing has changed."
      Git.Changed -> do
        Log.info "Committed legacy registry files."
        -- Now that we've written and pushed our commit, we also need to push some
        -- tags to trigger the legacy package sets release workflow.
        tagResult <- Eff.mapError (append "Failed to push tags to legacy registry: ") $ tagAndPush LegacyPackageSetsRepo do
          -- We push the stable tag (ie. just a compiler version) if one does not yet
          -- exist, and we always push the full tag.
          let stable = Version.print compilerKey
          Array.catMaybes
            [ Just printedTag
            , if Set.member stable packageSetsTags then Nothing else Just stable
            ]
        case tagResult of
          Git.NoChange ->
            Log.warn $ "Tried to push tags to legacy registry, but there was no effect (they already existed)."
          Git.Changed ->
            Log.info "Pushed new tags to legacy registry."

  -- | Write a file to the repository associated with the commit key, given a
  -- | callback that takes the file path of the repository on disk, writes the
  -- | file(s), and returns a commit message which is used to commit to the
  -- | repository. The result is pushed upstream.
  writeCommitPush :: forall r. Has Log r => String -> CommitKey -> (FilePath -> Eff r String String) -> Eff r String GitResult
  writeCommitPush gitError commitKey write = do
    let repoKey = commitKeyToRepoKey commitKey
    _ <- Eff.mapError (append gitError) (pull env repoKey)
    message <- write (repoPath env repoKey)
    Eff.mapError (append gitError) (commit commitKey message *> push repoKey)

  -- | Tag the repository with the given tags and push the result upstream.
  tagAndPush :: forall r. Has Log r => RepoKey -> Array String -> Eff r String GitResult
  tagAndPush key refs = do
    results <- traverse (Eff.attempt <<< tag key) refs
    let partition = partitionEithers results
    case Array.uncons partition.fail of
      Nothing | Array.any (_ == Git.Changed) partition.success -> pushTags key
      Nothing -> pure Git.NoChange
      Just { head } -> Eff.fail head

  -- | Commit the file(s) indicated by the commit key with a commit message.
  commit :: forall r. Has Log r => CommitKey -> String -> Eff r String GitResult
  commit commitKey message' = do
    let
      repoKey = commitKeyToRepoKey commitKey
      address = repoAddress env repoKey
      formatted = address.owner <> "/" <> address.repo
      message = appendJobIdToCommitMessage env.jobId message'
    case env.write of
      ReadOnly -> do
        Log.info $ "Skipping commit to repo " <> formatted <> " because write mode is 'ReadOnly'."
        pure Git.NoChange
      CommitAs committer ->
        Git.gitCommit { committer, address, commit: commitKeyToPaths commitKey, message } (repoPath env repoKey)

  -- | Push the repository at the given key, recording whether the push had any
  -- | effect (ie. if the repo was already up-to-date).
  push :: forall r. Has Log r => RepoKey -> Eff r String GitResult
  push repoKey = do
    let address = repoAddress env repoKey
    let formatted = address.owner <> "/" <> address.repo
    case env.write of
      ReadOnly -> do
        Log.info $ "Skipping push to repo " <> formatted <> " because write mode is 'ReadOnly'."
        pure Git.NoChange
      CommitAs committer ->
        Git.gitPush { address, committer } (repoPath env repoKey)

  -- | Tag the repository at the given key at its current commit with the tag
  tag :: forall r. Has Log r => RepoKey -> String -> Eff r String GitResult
  tag repoKey ref = do
    let address = repoAddress env repoKey
    let formatted = address.owner <> "/" <> address.repo
    case env.write of
      ReadOnly -> do
        Log.info $ "Skipping push to repo " <> formatted <> " because write mode is 'ReadOnly'."
        pure Git.NoChange
      CommitAs committer -> do
        let cwd = repoPath env repoKey
        existingTags <- Git.withGit cwd [ "tag", "--list" ] \error ->
          "Failed to list tags in local checkout " <> cwd <> ": " <> error
        if Array.elem ref $ String.split (String.Pattern "\n") existingTags then do
          Log.warn $ "Tag " <> ref <> " already exists."
          pure Git.NoChange
        else do
          _ <- Git.withGit cwd [ "config", "user.name", committer.name ] \error ->
            "Failed to configure git user name as " <> committer.name <> " in " <> cwd <> ": " <> error
          _ <- Git.withGit cwd [ "config", "user.email", "<" <> committer.email <> ">" ] \error ->
            "Failed to configure git user email as " <> committer.email <> " in " <> cwd <> ": " <> error
          _ <- Git.withGit cwd [ "tag", ref ] \error ->
            "Failed to create new tag " <> ref <> " in local checkout " <> cwd <> ": " <> error
          pure Git.Changed

  -- | Push the repository tags at the given key to its upstream.
  pushTags :: forall r. Has Log r => RepoKey -> Eff r String GitResult
  pushTags repoKey = do
    let address = repoAddress env repoKey
    let formatted = address.owner <> "/" <> address.repo
    case env.write of
      ReadOnly -> do
        Log.info $ "Skipping push to repo " <> formatted <> " because write mode is 'ReadOnly'."
        pure Git.NoChange
      CommitAs committer -> do
        let cwd = repoPath env repoKey
        let Git.AuthOrigin authOrigin = Git.mkAuthOrigin address committer
        output <- Git.withGit cwd [ "push", "--tags", authOrigin ] \error ->
          "Failed to push tags in local checkout " <> cwd <> ": " <> error
        if String.contains (String.Pattern "Everything up-to-date") output then pure Git.NoChange else pure Git.Changed

appendJobIdToCommitMessage :: Maybe JobId -> String -> String
appendJobIdToCommitMessage maybeJobId message = case maybeJobId of
  Nothing -> message
  Just jobId -> message <> "\n\nJob ID: " <> unwrap jobId

-- | Given the file path of a local manifest index on disk, read its contents.
readManifestIndexFromDisk :: forall s. Has Log s => FilePath -> Eff s String ManifestIndex
readManifestIndexFromDisk root = do
  paths <- Iris.fromAff $ FastGlob.match' root [ "**/*" ] { include: FastGlob.FilesOnly, ignore: [ "config.json", "README.md" ] }

  let
    packages = do
      let parsePath = Path.basename >>> \path -> lmap (Tuple path) (PackageName.parse path)
      partitionEithers $ map parsePath paths.succeeded

  unless (Array.null packages.fail) do
    Log.warn $ Array.fold
      [ "Some entries in the manifest index are not valid package names: "
      , Array.foldMap (\(Tuple path err) -> "\n  - " <> path <> ": " <> err) packages.fail
      ]

  entries <- Iris.fromAff $ map partitionEithers $ for packages.success (ManifestIndex.readEntryFile root)
  case entries.fail of
    [] -> case ManifestIndex.fromSet ManifestIndex.ConsiderRanges $ Set.fromFoldable $ Array.foldMap NonEmptyArray.toArray entries.success of
      Left errors -> do
        Log.debug $ "Could not read a valid manifest index from entry files: " <> Array.foldMap (Array.foldMap (\(Manifest { name, version }) -> "\n  - " <> formatPackageVersion name version) <<< NonEmptyArray.toArray) entries.success
        Eff.fail $ append "Unable to read manifest index (some packages are not satisfiable): " $ Array.foldMap (append "\n  - ") do
          Tuple name versions <- Map.toUnfoldable errors
          Tuple version dependency <- Map.toUnfoldable versions
          let
            dependencies = do
              Tuple depName depRange <- Map.toUnfoldable dependency
              [ PackageName.print depName <> "(" <> Range.print depRange <> ")" ]
          pure $ Array.fold [ formatPackageVersion name version, " cannot satisfy: ", String.joinWith ", " dependencies ]

      Right index -> do
        Log.debug "Successfully read manifest index."
        pure index

    failed ->
      Eff.fail $ append "Unable to read manifest index (some package entries cannot be decoded): " $ Array.foldMap (append "\n  - ") failed

-- | Given the file path of a directory of metadata on disk, read its contents.
readAllMetadataFromDisk :: forall s. Has Log s => FilePath -> Eff s String (Map PackageName Metadata)
readAllMetadataFromDisk metadataDir = do
  files <- Iris.fromAff (Aff.attempt (FS.Aff.readdir metadataDir)) >>= case _ of
    Left err ->
      Eff.fail $ "Could not metadata for all packages from path " <> metadataDir <> " due to an fs error: " <> Aff.message err
    Right paths ->
      pure paths

  let
    parsePath path = lmap (Tuple path) do
      base <- note "No .json suffix" $ String.stripSuffix (String.Pattern ".json") path
      name <- PackageName.parse base
      pure name

  let packages = partitionEithers (map parsePath files)
  unless (Array.null packages.fail) do
    Eff.fail $ Array.fold
      [ "Could not read metadata for all packages becauses some entries in the metadata directory are not valid package names:"
      , Array.foldMap (\(Tuple path err) -> "\n  - " <> path <> ": " <> err) packages.fail
      ]

  entries <- Iris.fromAff $ map partitionEithers $ for packages.success \name -> do
    result <- readJsonFile Metadata.codec (Path.concat [ metadataDir, PackageName.print name <> ".json" ])
    pure $ bimap (Tuple name) (Tuple name) result

  unless (Array.null entries.fail) do
    Eff.fail $ append "Could not read metadata for all packages because the metadata directory is invalid (some package metadata cannot be decoded):" $ Array.foldMap (\(Tuple name err) -> "\n  - " <> PackageName.print name <> ": " <> err) entries.fail

  Log.debug "Successfully read metadata entries."
  pure $ Map.fromFoldable entries.success

-- List all package set versions found in the package sets directory by reading
-- each package set filename.
listPackageSetVersions :: forall s. Has Log s => FilePath -> Eff s String (Array Version)
listPackageSetVersions packageSetsDir = do
  Log.debug "Reading all package set versions..."
  files <- Iris.fromAff (Aff.attempt (FS.Aff.readdir packageSetsDir)) >>= case _ of
    Left fsError ->
      Eff.fail $ "Failed to read package set directory at path " <> packageSetsDir <> " due to an fs error: " <> Aff.message fsError
    Right paths ->
      pure paths

  let
    versions :: { fail :: Array String, success :: Array Version }
    versions = partitionEithers $ files <#> \file -> do
      name <- note "File has no .json suffix" $ String.stripSuffix (String.Pattern ".json") file
      Version.parse name

  case versions.fail of
    [] -> pure versions.success
    xs -> do
      Log.warn $ "Some package sets have invalid names and have been skipped: " <> String.joinWith ", " xs
      pure versions.success
