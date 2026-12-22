-- | An effect for upgrading package sets, either in batch mode (all suggested
-- | changes must go in together) or in sequential mode (as many changes as
-- | possible will be added, and changes that would break the set are recorded.)
module Registry.App.Effect.PackageSets where

import Registry.App.Prelude

import Data.Array as Array
import Data.DateTime as DateTime
import Data.Filterable as Filterable
import Data.Foldable (foldM)
import Data.FoldableWithIndex (traverseWithIndex_)
import Data.Map as Map
import Data.Monoid as Monoid
import Data.Set as Set
import Data.String as String
import Data.Tuple (uncurry)
import Iris.Effect (class Has, type (&), None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.FS.Aff as FS.Aff
import Node.FS.Sync as FS.Sync
import Node.Path as Path
import Registry.App.CLI.Purs (CompilerFailure(..))
import Registry.App.CLI.Purs as Purs
import Registry.App.CLI.Tar as Tar
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Effect.Registry (RegistryRead)
import Registry.App.Effect.Registry as Registry
import Registry.App.Effect.Storage (Download)
import Registry.App.Effect.Storage as Storage
import Registry.App.Iris.Aff as Iris
import Registry.Foreign.FSExtra as FS.Extra
import Registry.ManifestIndex as ManifestIndex
import Registry.PackageName as PackageName
import Registry.Version as Version

data Change = Update Version | Remove

derive instance Eq Change

type ChangeSet = Map PackageName Change

type SequentialUpgradeResult =
  { failed :: ChangeSet
  , succeeded :: ChangeSet
  , result :: PackageSet
  }

newtype PackageSets = PackageSets
  { upgradeAtomic :: PackageSet -> Version -> ChangeSet -> Eff None String (Either String PackageSet)
  , upgradeSequential :: PackageSet -> Version -> ChangeSet -> Eff None String (Maybe SequentialUpgradeResult)
  }

-- | Upgrade the given package set using the provided compiler version and set
-- | of changes. If any change fails, then the upgrade is aborted and the
-- | unsuccessful changes are returned.
upgradeAtomic :: forall s. Has PackageSets s => PackageSet -> Version -> ChangeSet -> Eff s String (Either String PackageSet)
upgradeAtomic oldSet compiler changes = Eff.call \(PackageSets ops) -> ops.upgradeAtomic oldSet compiler changes

-- | Upgrade the given package set using the provided compiler version and set
-- | of changes. Any successful change is applied, and any unsuccessful changes
-- | are returned along with the new package set.
upgradeSequential :: forall s. Has PackageSets s => PackageSet -> Version -> ChangeSet -> Eff s String (Maybe SequentialUpgradeResult)
upgradeSequential oldSet compiler changes = do
  upgradeAtomic oldSet compiler changes >>= case _ of
    Left _ -> Eff.call \(PackageSets ops) -> ops.upgradeSequential oldSet compiler changes
    Right result -> pure $ Just { failed: Map.empty, succeeded: changes, result }

live :: forall s e. Has (RegistryRead & Download & Log) s => FilePath -> Eff s e PackageSets
live workdir = do
  services <- Eff.capture @(RegistryRead & Download & Log)
  pure $ PackageSets
    { upgradeAtomic: \oldSet compiler changes -> Eff.provide services $ atomic oldSet compiler changes
    , upgradeSequential: \oldSet compiler changes -> Eff.provide services $ sequential oldSet compiler changes
    }
  where
  atomic :: PackageSet -> Version -> ChangeSet -> Eff (RegistryRead & Download & Log) String (Either String PackageSet)
  atomic oldSet@(PackageSet { packages }) compiler changes = do
    Log.info $ "Performing atomic upgrade of package set " <> Version.print (un PackageSet oldSet).version

    -- Always clean up the backup directory, which is transient and may be
    -- left over from a previous crashed job. Clear the output first, since it
    -- may contain results from the interrupted build.
    do
      exists <- Eff.liftEffect $ FS.Sync.exists backupWorkDir
      when exists do
        Log.info "Interrupted package set upgrade, wiping output directory"
        Iris.fromAff $ FS.Extra.remove outputWorkDir
        Log.debug $ "Removing leftover backup directory " <> backupWorkDir
        Iris.fromAff $ FS.Extra.remove backupWorkDir

    -- Wipe the compiler output if the compiler version has changed, because
    -- output from a different compiler version is not safe to reuse.
    when (compiler /= (un PackageSet oldSet).compiler) do
      outputExists <- Eff.liftEffect $ FS.Sync.exists outputWorkDir
      when outputExists do
        Log.info $ "Compiler version changed, wiping output directory"
        Iris.fromAff $ FS.Extra.remove outputWorkDir

    -- Sync the packages directory: remove any extraneous packages left from
    -- a previous job, then install missing ones. This lets the compiler do
    -- incremental compilation when resubmitting the same or similar jobs.
    syncPackages packages

    installPackages packages
    compileInstalledPackages compiler >>= case _ of
      Left compilerError -> case compilerError of
        MissingCompiler -> Eff.fail $ printMissingCompiler compiler
        UnknownError error -> Eff.fail $ printUnknownError error
        CompilationError errors -> do
          Eff.fail $ Array.fold
            [ "Compilation failed, but the starting package set must compile in order to process a batch:\n\n"
            , printCompilationError errors
            ]
      Right _ -> pure unit

    attemptChanges compiler oldSet changes >>= case _ of
      Left error -> do
        Log.warn error
        pure (Left error)
      Right pending -> do
        newSet <- updatePackageSetMetadata compiler { previous: oldSet, pending } changes
        validatePackageSet newSet
        pure (Right newSet)

  sequential :: PackageSet -> Version -> ChangeSet -> Eff (RegistryRead & Download & Log) String (Maybe SequentialUpgradeResult)
  sequential oldSet@(PackageSet { packages }) compiler changes = do
    Log.info $ "Performing sequential upgrade of package set " <> Version.print (un PackageSet oldSet).version
    index <- Registry.readAllManifests

    let initial = { failed: Map.empty, succeeded: Map.empty, pending: oldSet }
    { failed, succeeded, pending } <- foldM step initial (orderChanges index packages changes)
    if Map.isEmpty succeeded then pure Nothing
    else do
      result <- updatePackageSetMetadata compiler { previous: oldSet, pending } succeeded
      validatePackageSet result
      pure $ Just { failed, succeeded, result }
    where
    step state (Tuple name change) = do
      attemptChanges compiler state.pending (Map.singleton name change) >>= case _ of
        Left error -> do
          Log.warn $ case change of
            Remove -> "Could not remove " <> PackageName.print name
            Update version -> "Could not add or update " <> formatPackageVersion name version
          Log.info error
          pure state { failed = Map.insert name change state.failed }
        Right pending -> do
          Log.info $ case change of
            Remove -> "Removed " <> PackageName.print name
            Update version -> "Added or updated " <> formatPackageVersion name version
          pure state { succeeded = Map.insert name change state.succeeded, pending = pending }

  packagesWorkDir :: FilePath
  packagesWorkDir = Path.concat [ workdir, "packages" ]

  outputWorkDir :: FilePath
  outputWorkDir = Path.concat [ workdir, "output" ]

  backupWorkDir :: FilePath
  backupWorkDir = Path.concat [ workdir, "output-backup" ]

  -- | Remove directories in packages/ that don't correspond to a package
  -- | in the target set. This prevents stale packages from being compiled.
  syncPackages :: forall t. Has Log t => Map PackageName Version -> Eff t String Unit
  syncPackages targetPackages = do
    packagesExist <- Eff.liftEffect $ FS.Sync.exists packagesWorkDir
    when packagesExist do
      existingDirs <- Iris.fromAff $ FS.Aff.readdir packagesWorkDir
      let extraneous = extraneousPackageDirs targetPackages existingDirs
      unless (Array.null extraneous) do
        Log.info $ "Removing " <> show (Array.length extraneous) <> " extraneous packages from previous job: " <> String.joinWith ", " extraneous
        Iris.fromAff $ for_ extraneous \dir ->
          FS.Extra.remove (Path.concat [ packagesWorkDir, dir ])

  printMissingCompiler version = "Compilation failed because compiler " <> Version.print version <> " is missing."
  printUnknownError error = "Compilation failed because of an unknown error: " <> error
  printCompilationError errors = "Compilation failed with errors:\n" <> Purs.printCompilerErrors errors

  -- Install all packages in a package set into a temporary directory, returning
  -- the reference to the installation directory. Installed packages have the
  -- form: "package-name-major.minor.patch" and are stored in the "packages"
  -- directory.
  installPackages :: Map PackageName Version -> Eff (RegistryRead & Download & Log) String Unit
  installPackages packages = do
    Log.debug "Installing package set packages..."
    Iris.fromAff $ FS.Extra.ensureDirectory packagesWorkDir
    forWithIndex_ packages installPackage

  -- Install a package into the packages directory, skipping installation if a
  -- previous installation already exists.
  installPackage :: PackageName -> Version -> Eff (RegistryRead & Download & Log) String Unit
  installPackage name version = do
    let formattedName = formatPackageVersion name version
    let extractedName = PackageName.print name <> "-" <> Version.print version
    let tarballName = extractedName <> ".tar.gz"
    let tarballPath = Path.concat [ packagesWorkDir, tarballName ]
    let extractedPath = Path.concat [ packagesWorkDir, extractedName ]
    let installPath = Path.concat [ packagesWorkDir, formattedName ]
    unlessM (Eff.liftEffect (FS.Sync.exists installPath)) $ do
      maybeMetadata <- Registry.readMetadata name
      case maybeMetadata >>= \(Metadata m) -> Map.lookup version m.published of
        Nothing -> Eff.fail $ "No metadata found for " <> formattedName
        Just { hash, bytes } -> do
          Log.debug $ "Installing " <> formattedName
          Storage.download name version tarballPath { hash, bytes }
          Tar.extract { cwd: packagesWorkDir, archive: tarballName }
          Iris.fromAff do
            FS.Extra.remove tarballPath
            FS.Aff.rename extractedPath installPath

  -- Delete packages from the packages directory
  removePackages :: forall t. Has Log t => Map PackageName Version -> Eff t String Unit
  removePackages = traverseWithIndex_ removePackage

  -- | Delete a package from the packages directory
  removePackage :: forall t. Has Log t => PackageName -> Version -> Eff t String Unit
  removePackage name version = do
    let formatted = formatPackageVersion name version
    Log.debug $ "Uninstalling " <> formatted
    Iris.fromAff $ FS.Extra.remove $ Path.concat [ packagesWorkDir, formatted ]

  -- | Compile all PureScript files in the given directory. Expects all packages
  -- | to be installed in a subdirectory "packages".
  compileInstalledPackages :: forall t. Has Log t => Version -> Eff t String (Either CompilerFailure String)
  compileInstalledPackages compiler = do
    Log.debug "Compiling installed packages..."
    let
      compile = Purs.compile
        { globs: [ Path.concat [ Path.basename packagesWorkDir, "**/*.purs" ] ]
        , profile: Purs.PackageSetBuild
        , version: Just compiler
        , cwd: Just workdir
        }
    result <- compile
    case result of
      Left err | Purs.isCompilerHeapExhaustion err -> do
        Log.warn "Compiler heap exhausted; clearing package-set output and retrying once."
        -- Clear the output directory to avoid an incremental build, but leave
        -- output-backup alone so it remains available for rollback.
        Iris.fromAff $ FS.Extra.remove outputWorkDir
        compile
      _ -> pure result

  -- Only a compilation error rejects the changes. Infrastructure failures abort the upgrade.
  attemptChanges :: Version -> PackageSet -> ChangeSet -> Eff (RegistryRead & Download & Log) String (Either String PackageSet)
  attemptChanges compiler (PackageSet set) changes = do
    Log.debug "Attempting batch of changes..."
    Iris.fromAff $ FS.Extra.copy { from: outputWorkDir, to: backupWorkDir, preserveTimestamps: true }
    let
      additions = changes # Map.mapMaybe case _ of
        Remove -> Nothing
        Update version -> Just version
      oldVersions = Map.intersection set.packages changes
    removePackages oldVersions
    installPackages additions
    compileInstalledPackages compiler >>= case _ of
      Left err -> do
        Iris.fromAff do
          FS.Extra.remove outputWorkDir
          FS.Extra.copy { from: backupWorkDir, to: outputWorkDir, preserveTimestamps: true }
        removePackages additions
        installPackages oldVersions
        Iris.fromAff $ FS.Extra.remove backupWorkDir
        case err of
          MissingCompiler -> Eff.fail $ printMissingCompiler compiler
          UnknownError error -> Eff.fail $ printUnknownError error
          CompilationError errors -> pure $ Left (printCompilationError errors)
      Right _ -> do
        Iris.fromAff $ FS.Extra.remove backupWorkDir
        let
          foldFn name existingSet = case _ of
            Remove -> Map.delete name existingSet
            Update version -> Map.insert name version existingSet
          newSet = foldlWithIndex foldFn set.packages changes
        pure $ Right $ PackageSet $ set { packages = newSet }

-- | Computes commit mesage for new package set publication.
-- | Note: The `PackageSet` argument is the old package set.
commitMessage :: PackageSet -> ChangeSet -> Version -> String
commitMessage (PackageSet set) accepted newVersion = String.joinWith "\n" $ fold
  [ [ "Release " <> Version.print newVersion <> " package set.\n" ]
  , guard (not (Array.null added)) $> (addedLines <> "\n")
  , guard (not (Array.null updated)) $> (updatedLines <> "\n")
  , guard (not (Array.null removed)) $> (removedLines <> "\n")
  ]
  where
  added = do
    Tuple packageName change <- Map.toUnfoldable accepted
    version <- case change of
      Remove -> []
      Update version -> [ version ]
    guard (not (Map.member packageName set.packages))
    pure $ Tuple packageName version

  addedLines = "New packages:\n" <> String.joinWith "\n" do
    Tuple packageName version <- added
    pure $ Array.fold [ "  - ", formatPackageVersion packageName version ]

  updated = do
    Tuple packageName change <- Map.toUnfoldable accepted
    version <- case change of
      Remove -> []
      Update version -> [ version ]
    previousVersion <- maybe [] pure (Map.lookup packageName set.packages)
    pure $ Tuple packageName { version, previousVersion }

  updatedLines = "Updated packages:\n" <> String.joinWith "\n" do
    Tuple packageName { version, previousVersion } <- updated
    pure $ Array.fold [ "  - ", formatPackageVersion packageName previousVersion, " -> ", Version.print version ]

  removed = do
    Tuple packageName change <- Map.toUnfoldable accepted
    guard (change == Remove)
    version <- maybe [] pure (Map.lookup packageName set.packages)
    pure $ Tuple packageName version

  removedLines = "Removed packages:\n" <> String.joinWith "\n" do
    Tuple packageName version <- removed
    pure $ Array.fold [ "  - ", formatPackageVersion packageName version ]

-- | Compute directory names in packages/ that don't correspond to any package
-- | in the target set and should be removed before compilation.
extraneousPackageDirs :: Map PackageName Version -> Array String -> Array String
extraneousPackageDirs targetPackages existingDirs = do
  let expectedDirs = Set.fromFoldable $ map (\(Tuple name version) -> formatPackageVersion name version) (Map.toUnfoldable targetPackages :: Array _)
  Array.filter (\dir -> not (Set.member dir expectedDirs)) existingDirs

-- | Computes new package set version from old package set and version information of successfully added/updated packages.
-- | Note: this must be called with the old `PackageSet` that has not had updates applied.
computeNewVersion :: Version -> PackageSet -> ChangeSet -> Version
computeNewVersion compiler (PackageSet set) changes = do
  let
    updates = changes # Map.mapMaybe case _ of
      Remove -> Nothing
      Update version -> Just version

  -- The compiler uses 0.MAJOR.MINOR versioning, so a minor version update
  -- corresponds with a major version package set.
  if (Version.minor compiler) > (Version.minor set.compiler) || Map.size updates < Map.size changes || isMajor updates then
    Version.bumpMajor set.version
  else if Version.patch compiler > Version.patch set.compiler || isMinor updates then
    Version.bumpMinor set.version
  else if isPatch updates then
    Version.bumpPatch set.version
  else
    set.version

  where
  -- Check for major version bumps for existing packages
  isMajor :: Map PackageName Version -> Boolean
  isMajor updates = Map.toUnfoldable updates # Array.any \(Tuple package version) -> fromMaybe false do
    prevVersion <- Map.lookup package set.packages
    pure (version >= Version.bumpMajor prevVersion)

  -- Check for minor version bumps for existing packages or package introductions
  isMinor :: Map PackageName Version -> Boolean
  isMinor updates = Map.toUnfoldable updates # Array.any \(Tuple package version) -> fromMaybe true do
    prevVersion <- Map.lookup package set.packages
    pure (version >= Version.bumpMinor prevVersion)

  -- Check for patch version bumps for existing packages
  isPatch :: Map PackageName Version -> Boolean
  isPatch updates = Map.toUnfoldable updates # Array.any \(Tuple package version) -> fromMaybe false do
    prevVersion <- Map.lookup package set.packages
    pure (version >= Version.bumpPatch prevVersion)

type ValidatedCandidates =
  { accepted :: Map PackageName (Maybe Version)
  , rejected :: Map PackageName { reason :: String, value :: Maybe Version }
  }

-- | Validate a package set is self-contained, ignoring version bounds.
validatePackageSet :: forall s. Has (RegistryRead & Log) s => PackageSet -> Eff s String Unit
validatePackageSet (PackageSet set) = do
  Log.debug $ "Validating package set version " <> Version.print set.version
  index <- Registry.readAllManifests

  let
    printedVersion = Version.print set.version

    -- First, we need to associate manifests with each package in the set so
    -- we can verify their dependencies.
    manifests = do
      Tuple name version <- Map.toUnfoldable set.packages
      case ManifestIndex.lookup name version index of
        Nothing -> pure $ Left { name, version }
        Just manifest -> pure $ Right manifest

    -- No unregistered package versions are allowed in the package sets, so it
    -- should be impossible for the lookup to fail. Nevertheless, we need to
    -- verify that is in fact the case.
    { fail, success } = partitionEithers manifests

  -- If we failed to look up one or more manifests then the package versions are
  -- unregistered according to the index, and therefore the set is invalid.
  when (not (Array.null fail)) do
    Log.error $ Array.fold
      [ "Package set " <> printedVersion <> " is invalid because some package versions are not registered in the manifest index:"
      , Array.foldMap (\package -> "\n  - " <> formatPackageVersion package.name package.version) fail
      ]
    Eff.fail $ "Package set " <> printedVersion <> " is invalid because it includes unregistered package versions."

  let
    -- We can now attempt to produce a self-contained manifest index from the
    -- collected manifests. If this fails then the package set is not
    -- self-contained.
    Tuple unsatisfied _ = ManifestIndex.maximalIndex ManifestIndex.IgnoreRanges (Set.fromFoldable success)

  -- Otherwise, we can check if we were able to produce an index from the
  -- package set alone, without errors.
  unless (Map.isEmpty unsatisfied) do
    let
      failures = do
        Tuple name versions <- Map.toUnfoldable unsatisfied
        Tuple version dependencies <- Map.toUnfoldable versions
        [ { name, version, dependencies } ]

    Log.error $ Array.fold
      [ "Package set " <> printedVersion <> " is invalid because some package versions have unsatisfied dependencies:"
      , failures # Array.foldMap \package -> Array.fold
          [ "\n  - "
          , formatPackageVersion package.name package.version
          , "("
          , String.joinWith ", " (map PackageName.print (Array.fromFoldable (Map.keys package.dependencies)))
          , ")"
          ]
      ]

    Eff.fail $ "Package set " <> printedVersion <> " is invalid because some package versions have unsatisfied dependencies."

-- | Validate a provided set of package set candidates. Should be used before
-- | attempting to process a batch of packages for a package set.
validatePackageSetCandidates
  :: ManifestIndex
  -> PackageSet
  -> Map PackageName (Maybe Version)
  -> ValidatedCandidates
validatePackageSetCandidates index (PackageSet { packages: previousPackages }) candidates = do
  let { yes: removalCandidates, no: updateCandidates } = Filterable.partition isNothing candidates
  -- Updates cannot rely on packages marked for removal. Only accepted updates
  -- can replace the old versions when we check which removals are safe.
  let updates = prune (Map.difference previousPackages removalCandidates) updateCandidates
  let removals = prune (Map.union (Map.catMaybes updates.accepted) previousPackages) removalCandidates
  { accepted: Map.union updates.accepted removals.accepted
  , rejected: Map.union updates.rejected removals.rejected
  }
  where
  -- Check each round against the same tentative set. Rejecting a change can
  -- drop a new dependency or restore a dependent that blocks another removal.
  prune :: Map PackageName Version -> Map PackageName (Maybe Version) -> ValidatedCandidates
  prune base = go Map.empty
    where
    go rejected accepted = do
      let
        packages = Map.union (Map.catMaybes accepted) (Map.difference base accepted)
        failures = accepted # Map.mapMaybeWithKey \name value -> do
          let
            check = case value of
              Nothing -> validateRemoval packages name
              Just version -> validateUpdate packages name version
          case check of
            Left reason -> Just { reason, value }
            Right _ -> Nothing
      if Map.isEmpty failures then { accepted, rejected }
      else go (Map.union failures rejected) (Map.difference accepted failures)

  validateUpdate :: Map PackageName Version -> PackageName -> Version -> Either String Unit
  validateUpdate packages name version = do
    -- A package can't be "updated" to a lower version of a package that already
    -- exists in the package set.
    case Map.lookup name previousPackages of
      Nothing -> Right unit
      Just v | v < version -> Right unit
      Just v | v == version -> Left "This version already exists in the package set."
      Just v -> Left $ "A higher version already exists in the package set: " <> Version.print v

    -- A package can only be added to the package set if all its dependencies
    -- already exist in the package set or the batch being processed.
    let noManifestError = "No manifest entry exists in the registry index."
    Manifest manifest <- note noManifestError (ManifestIndex.lookup name version index)

    case Array.fromFoldable (Map.keys (Map.difference manifest.dependencies packages)) of
      [] -> pure unit
      missing -> do
        let formatMissing = String.joinWith ", " <<< map PackageName.print
        Left $ "Missing dependencies (" <> formatMissing missing <> ")"

  validateRemoval :: Map PackageName Version -> PackageName -> Either String Unit
  validateRemoval packages name = do
    case Array.filter (dependsOn name) (Map.toUnfoldable packages) of
      [] -> pure unit
      dependents -> do
        let formatMissing = String.joinWith ", " <<< map (uncurry formatPackageVersion)
        Left $ "Has dependents that aren't also being removed (" <> formatMissing dependents <> ")"

  dependsOn :: PackageName -> Tuple PackageName Version -> Boolean
  dependsOn removal (Tuple package version) = fromMaybe false do
    Manifest manifest <- ManifestIndex.lookup package version index
    pure $ Map.member removal manifest.dependencies

printRejections :: Map PackageName { reason :: String, value :: Maybe Version } -> String
printRejections rejections = do
  let sift { value, reason } = maybe (Left reason) (\version -> Right { reason, version }) value
  let { left, right } = Filterable.partitionMap sift rejections
  Array.fold
    [ Monoid.guard (not Map.isEmpty left) do
        let init = "Cannot be removed:"
        left # flip foldlWithIndex init \name acc reason ->
          acc <> "\n  - " <> printRemoval name reason
    , Monoid.guard (not Map.isEmpty right) do
        let init = "Cannot be added or updated:"
        right # flip foldlWithIndex init \name acc val ->
          acc <> "\n  - " <> printUpdate name val
    ]
  where
  printUpdate name { version, reason } =
    formatPackageVersion name version <> ": " <> reason

  printRemoval name reason =
    PackageName.print name <> ": " <> reason

updatePackageSetMetadata :: forall s. Version -> { previous :: PackageSet, pending :: PackageSet } -> ChangeSet -> Eff s String PackageSet
updatePackageSetMetadata compiler { previous, pending: PackageSet pending } changes = do
  now <- Eff.liftEffect nowUTC
  let version = computeNewVersion compiler previous changes
  pure $ PackageSet (pending { compiler = compiler, version = version, published = DateTime.date now })

-- | Order a set of changes for sequential processing. Updates are processed in
-- | topological order (dependencies first), then removals are processed in
-- | reverse topological order (dependents first). This ensures:
-- | 1. Dependencies are updated before their dependents
-- | 2. Dependents are removed before their dependencies
-- |
-- | Updates are processed before removals because updates can enable removals
-- | (by removing dependencies on packages being removed), but removals never
-- | enable updates. For example, if A depends on B and both are in the change
-- | set where A is updated (to no longer depend on B) and B is removed, then
-- | A must be updated first so B's removal doesn't fail due to A's dependency.
orderChanges :: ManifestIndex -> Map PackageName Version -> ChangeSet -> Array (Tuple PackageName Change)
orderChanges index packages changes = sortedUpdates <> sortedRemovals
  where
  sortedPackages = ManifestIndex.toSortedArray ManifestIndex.IgnoreRanges index

  -- Updates should be processed in topological order (dependencies first)
  -- so that dependencies are updated before their dependents.
  sortedUpdates = sortedPackages # Array.mapMaybe \(Manifest { name, version }) -> case Map.lookup name changes of
    Just (Update updateVersion) | version == updateVersion -> Just (Tuple name (Update version))
    _ -> Nothing

  -- Removals should be processed in reverse topological order (dependents
  -- first) so that dependents are removed before their dependencies.
  sortedRemovals = sortedPackages # Array.reverse # Array.mapMaybe \(Manifest { name, version }) ->
    case Map.lookup name changes, Map.lookup name packages of
      Just Remove, Just prevVersion | version == prevVersion -> Just (Tuple name Remove)
      _, _ -> Nothing
