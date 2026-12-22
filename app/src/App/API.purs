module Registry.App.API
  ( Compilation
  , CompilerCache(..)
  , LicenseValidationError(..)
  , ManifestOrigin(..)
  , ParsedManifest
  , PublishedPackage
  , PublishServices
  , PublishResult
  , PursGraph
  , PursGraphCache(..)
  , authenticated
  , copyPackageSourceFiles
  , findAllCompilers
  , formatPursuitResolutions
  , getPacchettiBotti
  , packageSetUpdate
  , packagingTeam
  , parseSourceManifest
  , printLicenseValidationError
  , publish
  , resumePublish
  , removeIgnoredTarballFiles
  , validateLicense
  ) where

import Registry.App.Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Codec.JSON as CJ
import Data.Codec.JSON.Common as CJ.Common
import Data.Codec.JSON.Record as CJ.Record
import Data.Foldable (traverse_)
import Data.FoldableWithIndex (foldMapWithIndex)
import Data.Map as Map
import Data.Newtype (over)
import Data.Number.Format as Number.Format
import Data.Set as Set
import Data.Set.NonEmpty as NonEmptySet
import Data.String as String
import Data.String.CodeUnits as String.CodeUnits
import Data.String.NonEmpty as NonEmptyString
import Data.String.Regex as Regex
import Effect.Aff as Aff
import Iris.Effect (class Has, type (&))
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import JSON as JSON
import Node.ChildProcess.Types (Exit(..))
import Node.FS.Aff as FS.Aff
import Node.FS.Stats as FS.Stats
import Node.FS.Sync as FS.Sync
import Node.Path as Path
import Parsing as Parsing
import Parsing.Combinators as Parsing.Combinators
import Parsing.Combinators.Array as Parsing.Combinators.Array
import Parsing.String as Parsing.String
import Registry.API.V1 (PackageSetJobData, PublishJobDisposition(..))
import Registry.App.Auth as Auth
import Registry.App.CLI.Licensee as Licensee
import Registry.App.CLI.Process as Process
import Registry.App.CLI.Purs (CompilerFailure(..))
import Registry.App.CLI.Purs as Purs
import Registry.App.CLI.PursVersions as PursVersions
import Registry.App.CLI.Tar as Tar
import Registry.App.Effect.Cache (class CacheKey, class FsEncodable, Cache)
import Registry.App.Effect.Cache as Cache
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Effect.PackageSets (Change(..), PackageSets)
import Registry.App.Effect.PackageSets as PackageSets
import Registry.App.Effect.Pursuit (Pursuit)
import Registry.App.Effect.Pursuit as Pursuit
import Registry.App.Effect.Registry (RegistryRead, RegistryWrite)
import Registry.App.Effect.Registry as Registry
import Registry.App.Effect.Source (Source)
import Registry.App.Effect.Source as Source
import Registry.App.Effect.Storage (Download, Storage)
import Registry.App.Effect.Storage as Storage
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Temp as Temp
import Registry.App.Legacy.Manifest as Legacy.Manifest
import Registry.App.Legacy.Types (RawPackageName(..), rawPackageNameMapCodec)
import Registry.App.Manifest.SpagoYaml as SpagoYaml
import Registry.App.Server.MatrixBuilder as MatrixBuilder
import Registry.Constants (ignoredDirectories, ignoredFiles, ignoredGlobs, includedGlobs, includedInsensitiveGlobs)
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.FastGlob as FastGlob
import Registry.Foreign.Octokit (Team)
import Registry.Internal.Codec as Internal.Codec
import Registry.Internal.Path as Internal.Path
import Registry.License as License
import Registry.Location as Location
import Registry.Manifest as Manifest
import Registry.Metadata as Metadata
import Registry.Operation (AuthenticatedData, AuthenticatedPackageOperation(..), PublishData)
import Registry.Operation as Operation
import Registry.Operation.Validation (UnpublishError(..), validateNoExcludedObligatoryFiles)
import Registry.Operation.Validation as Operation.Validation
import Registry.Owner as Owner
import Registry.PackageName as PackageName
import Registry.PackageSet as PackageSet
import Registry.PursGraph (ModuleName(..))
import Registry.PursGraph as PursGraph
import Registry.Range as Range
import Registry.Sha256 as Sha256
import Registry.Solver (CompilerIndex, SolverErrors)
import Registry.Solver as Solver
import Registry.Version as Version

-- | Tracks which manifest format was used to produce a Manifest.
data ManifestOrigin
  = FromPursJson
  | FromSpagoYaml
  | FromBowerJson
  | FromSpagoDhall

derive instance Eq ManifestOrigin

-- | A parsed manifest along with which format it originated from.
type ParsedManifest = { manifest :: Manifest, origin :: ManifestOrigin }

type ManifestLicenseField = { license :: String }

manifestLicenseFieldCodec :: CJ.Codec ManifestLicenseField
manifestLicenseFieldCodec = CJ.named "ManifestLicenseField" $ CJ.Record.object
  { license: CJ.string
  }

validateCanonicalManifestLicense :: String -> Either String Unit
validateCanonicalManifestLicense input = do
  { license } <- case parseJson manifestLicenseFieldCodec input of
    Left err -> Left $ CJ.DecodeError.print err
    Right decoded -> Right decoded
  void $ License.parseCanonical license

-- | Effect row for package set updates. Authentication is done at the API
-- | boundary, so we don't need GITHUB_EVENT_ENV effects here.
-- | Process a package set update from a queued job. Authentication has already
-- | been verified at the API boundary, so we don't need to check team membership.
packageSetUpdate :: forall s. Has (RegistryRead & RegistryWrite & PackageSets & Log) s => PackageSetJobData -> Eff s String Unit
packageSetUpdate details = do
  let Operation.PackageSetUpdate payload = details.payload

  Log.debug $ "Package set update job starting with payload:\n" <> stringifyJson Operation.packageSetUpdateCodec payload

  latestPackageSet <- Registry.readLatestPackageSet >>= case _ of
    Nothing -> do
      Log.error "Could not read latest package set, but there must be an initial package set to process an update."
      Eff.fail "There is no latest package set."
    Just set -> pure set

  Log.debug $ "Most recent package set was " <> stringifyJson PackageSet.codec latestPackageSet
  let prevCompiler = (un PackageSet latestPackageSet).compiler
  let prevPackages = (un PackageSet latestPackageSet).packages

  -- Note: authentication for restricted operations (compiler change, package removal)
  -- is handled at the API boundary in the Router, not here.

  -- The compiler version cannot be downgraded.
  for_ payload.compiler \version -> when (version < prevCompiler) do
    Log.error $ "New compiler version " <> Version.print version <> " is lower than the previous package set compiler " <> Version.print prevCompiler
    Eff.fail $ Array.fold
      [ "You are downgrading the compiler used in the package set from "
      , "the current version (" <> Version.print prevCompiler <> ") "
      , "to a lower version (" <> Version.print version <> "). "
      , "The package set compiler version cannot be downgraded."
      ]

  -- Package versions cannot be downgraded, either.
  let
    downgradedPackages = Array.catMaybes do
      Tuple name version <- Map.toUnfoldable payload.packages
      pure do
        newVersion <- version
        prevVersion <- Map.lookup name prevPackages
        -- We want to fail if the existing version is greater than the
        -- new proposed version.
        guard (prevVersion > newVersion)
        pure (Tuple name { old: prevVersion, new: newVersion })

  when (not (Array.null downgradedPackages)) do
    Eff.fail $ Array.fold
      [ "You are attempting to downgrade one or more package versions from "
      , "their version in the previous set, but this is not allowed in the "
      , " package sets. Affected packages:\n\n"
      , String.joinWith "\n" $ downgradedPackages <#> \(Tuple name { old, new }) ->
          "  - " <> PackageName.print name <> " from " <> Version.print old <> " to " <> Version.print new
      ]

  -- With these conditions met, we can attempt to process the batch with the
  -- new packages and/or compiler version. Note: if the compiler is updated to
  -- a version that isn't supported by the registry then an 'unsupported
  -- compiler' error will be thrown.

  -- TODO: The candidates really ought to be a ChangeSet, and the validation
  -- function should probably be effectful and only fetch the manifests it needs
  -- on-demand instead of requiring the entire index.
  manifestIndex <- Registry.readAllManifests
  PackageSets.validatePackageSet latestPackageSet
  let candidates = PackageSets.validatePackageSetCandidates manifestIndex latestPackageSet payload.packages

  unless (Map.isEmpty candidates.rejected) do
    Eff.fail $ String.joinWith "\n"
      [ "One or more packages in the suggested batch cannot be processed.\n"
      , PackageSets.printRejections candidates.rejected
      ]

  when (Map.isEmpty candidates.accepted) $ case payload.compiler of
    Just compiler | compiler > prevCompiler ->
      Log.debug $ "No packages in the suggested batch can be processed, but the compiler version " <> Version.print compiler <> " was upgraded."
    _ ->
      Eff.fail "No packages in the suggested batch can be processed (all failed validation checks) and the compiler version was not upgraded, so there is no upgrade to perform."

  let changeSet = candidates.accepted <#> maybe Remove Update
  Log.notice "Attempting to build package set update."
  PackageSets.upgradeSequential latestPackageSet (fromMaybe prevCompiler payload.compiler) changeSet >>= case _ of
    Nothing ->
      Eff.fail "No packages could be added to the package set. All packages failed to compile."
    Just { failed, succeeded, result: packageSet } -> do
      unless (Map.isEmpty failed) do
        let
          formatFailed = String.joinWith "\n" $ Array.catMaybes $ flip map (Map.toUnfoldable failed) \(Tuple name change) ->
            case change of
              PackageSets.Update version -> Just $ "  - " <> formatPackageVersion name version
              PackageSets.Remove -> Nothing
        Log.warn $ "Some packages could not be added to the set:\n" <> formatFailed
      let commitMessage = PackageSets.commitMessage latestPackageSet succeeded (un PackageSet packageSet).version
      Registry.writePackageSet packageSet commitMessage
      Log.notice "Built and released a new package set! Now mirroring to the package-sets repo..."
      Registry.mirrorPackageSet packageSet
      Log.notice "Mirrored a new legacy package set."

-- | Run an authenticated package operation, ie. an unpublish or a transfer.
authenticated :: forall s. Has (RegistryRead & RegistryWrite & Storage & Log) s => Owner -> AuthenticatedData -> Eff s String Unit
authenticated pacchettiBotti auth = case auth.payload of
  Unpublish payload -> do
    Log.debug $ "Processing authorized unpublish operation with payload: " <> stringifyJson Operation.authenticatedCodec auth
    let formatted = formatPackageVersion payload.name payload.version
    metadata <- Registry.readMetadata payload.name >>= case _ of
      Nothing -> do
        Log.error $ "No metadata found for package " <> PackageName.print payload.name
        Eff.fail $ "This package cannot be unpublished because it has not been published before (no metadata was found)."
      Just value -> pure value

    now <- Eff.liftEffect nowUTC
    published <- case Operation.Validation.validateUnpublish now payload.version metadata of
      Left NotPublished ->
        Eff.fail $ "Cannot unpublish " <> formatted <> " because this version has not been published."
      Left AlreadyUnpublished ->
        Eff.fail $ "Cannot unpublish " <> formatted <> " because it has already been unpublished."
      Left InternalError -> do
        Log.error $ formatted <> " is listed as both published and unpublished, which should be impossible!"
        Eff.fail $ "Cannot unpublish " <> formatted <> " due to an internal error."
      Left (PastTimeLimit { difference, limit }) ->
        Eff.fail $ Array.fold
          [ "Cannot unpublish " <> formatted <> " because it was published " <> Number.Format.toString (unwrap difference) <> " hours ago. "
          , "Packages can only be unpublished for " <> Number.Format.toString (unwrap limit) <> " hours after publication."
          ]
      Right published -> do
        Log.debug $ formatted <> " is an unpublishable version, continuing..."
        pure published

    let owners = maybe [] NonEmptyArray.toArray (un Metadata metadata).owners
    Iris.fromAff (Auth.verifyPayload pacchettiBotti owners auth) >>= case _ of
      Left _ | [] <- owners -> do
        Log.error $ "Unpublishing is an authenticated operation, but no owners were listed in the metadata: " <> stringifyJson Metadata.codec metadata
        Eff.fail $ String.joinWith " "
          [ "Cannot verify package ownership because no owners are listed in the package metadata."
          , "Please publish a package version with your SSH public key in the owners field."
          , "You can then retry unpublishing this version by authenticating with your private key."
          ]
      Left error -> do
        Log.error $ Array.fold
          [ "Failed to verify signed payload against owners with error:\n\n" <> error
          , "\n\nusing owners\n"
          , String.joinWith "\n" $ stringifyJson Owner.codec <$> owners
          ]
        Eff.fail $ "Could not unpublish " <> formatted <> " because we could not authenticate ownership of the package."
      Right _ -> do
        Log.debug $ "Successfully authenticated ownership of " <> formatted <> ", unpublishing..."
        let
          unpublished = { reason: payload.reason, publishedTime: published.publishedTime, unpublishedTime: now }
          updated = metadata # over Metadata \prev -> prev
            { published = Map.delete payload.version prev.published
            , unpublished = Map.insert payload.version unpublished prev.unpublished
            }
        -- Delete the manifest entry first so ManifestIndex.delete can fail if other
        -- packages still depend on this version. This way, we detect dependency
        -- violations before performing any irreversible side effects like deleting
        -- the tarball from storage.
        Registry.deleteManifest payload.name payload.version
        Storage.delete payload.name payload.version
        Registry.writeMetadata payload.name updated
        Log.notice $ "Unpublished " <> formatted <> "!"

  Transfer payload -> do
    Log.debug $ "Processing authorized transfer operation with payload: " <> stringifyJson Operation.authenticatedCodec auth
    metadata <- Registry.readMetadata payload.name >>= case _ of
      Nothing -> do
        Log.error $ "No metadata found for package " <> PackageName.print payload.name
        Eff.fail $ "This package cannot be transferred because it has not been published before (no metadata was found)."
      Just value -> pure value

    let owners = maybe [] NonEmptyArray.toArray (un Metadata metadata).owners
    Iris.fromAff (Auth.verifyPayload pacchettiBotti owners auth) >>= case _ of
      Left _ | [] <- owners -> do
        Log.error $ "Transferring is an authenticated operation, but no owners were listed in the metadata: " <> stringifyJson Metadata.codec metadata
        Eff.fail $ String.joinWith " "
          [ "Cannot verify package ownership because no owners are listed in the package metadata."
          , "Please publish a package version with your SSH public key in the owners field."
          , "You can then retry transferring this version by authenticating with your private key."
          ]
      Left error -> do
        Log.error $ Array.fold
          [ "Failed to verify signed payload against owners with error:\n\n" <> error
          , "\n\nusing owners\n"
          , String.joinWith "\n" $ stringifyJson Owner.codec <$> owners
          ]
        Eff.fail $ "Could not transfer your package because we could not authenticate your ownership."
      Right _ -> do
        Log.debug $ "Successfully authenticated ownership of " <> PackageName.print payload.name <> ", transferring..."
        let updated = metadata # over Metadata _ { location = payload.newLocation }
        Registry.writeMetadata payload.name updated
        Log.notice "Successfully transferred your package!"

type PublishServices = Log & RegistryRead & RegistryWrite & Storage & Download & Source & Pursuit & CompilerCache & PursGraphCache

type PublishedPackage =
  { compiler :: Version
  , dependencies :: Map PackageName Range
  , version :: Version
  }

type PublishResult =
  { disposition :: PublishJobDisposition
  , matrix :: Maybe PublishedPackage
  }

-- | Resolve both compiler and resolutions for a publish operation.
-- | Will come up with some sort of plan if not provided with a compiler and/or resolutions.
resolveCompilerAndDeps
  :: forall s
   . Has Log s
  => CompilerIndex
  -> Manifest
  -> Maybe Version -- payload.compiler
  -> Maybe (Map PackageName Version) -- payload.resolutions
  -> Eff s String { compiler :: Version, resolutions :: Map PackageName Version }
resolveCompilerAndDeps compilerIndex manifest@(Manifest { dependencies }) maybeCompiler maybeResolutions = do
  Log.debug "Resolving compiler and dependencies..."
  case maybeCompiler of
    -- if we have a compiler we can worry about the rest of the build plan
    Just compiler -> do
      Log.debug $ "Using provided compiler " <> Version.print compiler
      resolutions <- case maybeResolutions of
        -- resolutions are provided so we just check them over
        Just provided -> do
          validateResolutions manifest provided
          pure provided
        -- no resolutions, invoke the solver with the compiler + dependencies
        Nothing ->
          case Operation.Validation.validateDependenciesSolve compiler manifest compilerIndex of
            Left errors -> Eff.fail $ formatSolverErrors errors
            Right resolutions -> pure resolutions
      pure { compiler, resolutions }

    -- no compiler provided, we can figure it out. We only need one for publishing anyways
    Nothing -> do
      Log.debug "No compiler provided, solving for compiler and resolutions"
      -- If resolutions are provided, validate them against the manifest first
      for_ maybeResolutions \provided -> validateResolutions manifest provided
      let deps = maybe dependencies (map Range.exact) maybeResolutions
      Tuple compiler resolutions <- do
        allCompilers <- PursVersions.pursVersions
        let
          -- we pass in all compilers so the solver can pick one
          allCompilersRange = Range.mk
            (NonEmptyArray.head allCompilers)
            (Version.bumpPatch (NonEmptyArray.last allCompilers))
        case allCompilersRange of
          Nothing -> Eff.fail "Could not construct compiler range"
          Just range ->
            case Solver.solveWithCompiler range compilerIndex deps of
              Left errors -> Eff.fail $ formatSolverErrors errors
              Right result -> pure result

      Log.info $ "Discovered compiler " <> Version.print compiler
      pure { compiler, resolutions }
  where
  formatSolverErrors errors = String.joinWith "\n"
    [ "Could not produce valid dependencies for manifest."
    , "```"
    , errors # foldMapWithIndex \index error -> String.joinWith "\n"
        [ "[Error " <> show (index + 1) <> "]"
        , Solver.printSolverError error
        ]
    , "```"
    ]

-- | Detect which manifest format is present in the package directory.
-- | Tries formats in order of preference: purs.json, spago.yaml, bower.json,
-- | spago.dhall+packages.dhall. Throws if no supported manifest format is found.
detectManifestOrigin
  :: forall s
   . FilePath
  -> Eff s String ManifestOrigin
detectManifestOrigin packageDir = do
  let
    pursJsonPath = Path.concat [ packageDir, "purs.json" ]
    spagoYamlPath = Path.concat [ packageDir, "spago.yaml" ]
    bowerJsonPath = Path.concat [ packageDir, "bower.json" ]
    spagoDhallPath = Path.concat [ packageDir, "spago.dhall" ]
    packagesDhallPath = Path.concat [ packageDir, "packages.dhall" ]

  hasPursJson <- Eff.liftEffect $ FS.Sync.exists pursJsonPath
  hasSpagoYaml <- Eff.liftEffect $ FS.Sync.exists spagoYamlPath
  hasBowerJson <- Eff.liftEffect $ FS.Sync.exists bowerJsonPath
  hasSpagoDhall <- Eff.liftEffect $ FS.Sync.exists spagoDhallPath
  hasPackagesDhall <- Eff.liftEffect $ FS.Sync.exists packagesDhallPath

  if hasPursJson then pure FromPursJson
  else if hasSpagoYaml then pure FromSpagoYaml
  -- These are legacy formats which will be removed at some point after August 1, 2026
  else if hasBowerJson then pure FromBowerJson
  else if hasSpagoDhall && hasPackagesDhall then pure FromSpagoDhall
  else if hasSpagoDhall then
    Eff.fail "Package source contains a spago.dhall file but is missing a packages.dhall file required for publishing."
  else
    Eff.fail "Package source does not contain a purs.json, spago.yaml, bower.json, or spago.dhall manifest file."

-- | Parse a manifest from the package source directory. Returns the parsed
-- | manifest along with which format it originated from.
parseSourceManifest
  :: forall s
   . Has Log s
  => FilePath
  -> { packageDir :: FilePath, name :: PackageName, version :: Version, ref :: String, location :: Location }
  -> Eff s String ParsedManifest
parseSourceManifest dhallTypes { packageDir, name, version, ref, location } = do
  origin <- detectManifestOrigin packageDir
  manifest <- case origin of
    FromPursJson -> do
      let pursJsonPath = Path.concat [ packageDir, "purs.json" ]
      string <- Iris.fromAff (Aff.attempt (FS.Aff.readTextFile UTF8 pursJsonPath)) >>= case _ of
        Left error -> Eff.fail $ "Could not read purs.json from path " <> pursJsonPath <> ": " <> Aff.message error
        Right s -> pure s
      Iris.fromAff (jsonToDhallManifest dhallTypes string) >>= case _ of
        Left error -> do
          Log.error $ "Manifest does not typecheck: " <> error
          Eff.fail $ "Found a valid purs.json file in the package source, but it does not typecheck."
        Right _ -> case validateCanonicalManifestLicense string of
          Left err -> do
            Log.error $ "Manifest license is not canonical: " <> err
            Eff.fail $ "Found a purs.json file in the package source, but its license field is not canonical."
          Right _ -> case parseJson Manifest.codec string of
            Left err -> do
              Log.error $ "Failed to parse manifest: " <> CJ.DecodeError.print err
              Eff.fail $ "Found a purs.json file in the package source, but it could not be decoded."
            Right m -> do
              Log.debug $ "Read a valid purs.json manifest from the package source:\n" <> stringifyJson Manifest.codec m
              pure m

    FromSpagoYaml -> do
      let spagoYamlPath = Path.concat [ packageDir, "spago.yaml" ]
      Log.notice $ "Package source does not have a purs.json file, creating one from your spago.yaml file..."
      Iris.fromAff (SpagoYaml.readSpagoYaml spagoYamlPath) >>= case _ of
        Left readErr -> Eff.fail $ "Could not publish your package - a spago.yaml was present, but it was not possible to read it:\n" <> readErr
        Right config -> case SpagoYaml.spagoYamlToManifest ref config of
          Left err -> Eff.fail $ "Could not publish your package - there was an error while converting your spago.yaml into a purs.json manifest:\n" <> err
          Right m -> do
            Log.notice $ Array.fold
              [ "Converted your spago.yaml into a purs.json manifest to use for publishing:"
              , "\n```json\n"
              , printJson Manifest.codec m
              , "\n```\n"
              ]
            pure m

    FromBowerJson -> do
      let bowerJsonPath = Path.concat [ packageDir, "bower.json" ]
      Log.notice $ "Package source does not have a purs.json or spago.yaml file, creating one from your bower.json file..."
      string <- Iris.fromAff (Aff.attempt (FS.Aff.readTextFile UTF8 bowerJsonPath)) >>= case _ of
        Left error -> Eff.fail $ "Could not read bower.json from path " <> bowerJsonPath <> ": " <> Aff.message error
        Right s -> pure s
      case parseJson Legacy.Manifest.bowerfileCodec string of
        Left err -> do
          Log.error $ "Failed to parse bower.json: " <> CJ.DecodeError.print err
          Eff.fail $ "Found a bower.json file in the package source, but it could not be decoded."
        Right bowerfile -> case Legacy.Manifest.bowerfileToPursJson bowerfile of
          Left err ->
            Eff.fail $ "Could not convert bower.json to purs.json manifest: " <> err
          Right { license, description, dependencies } -> do
            let
              manifest = Manifest
                { name
                , version
                , license
                , location
                , ref
                , description
                , dependencies
                , includeFiles: Nothing
                , excludeFiles: Nothing
                , owners: Nothing
                }
            Log.notice $ Array.fold
              [ "Converted your bower.json into a purs.json manifest to use for publishing:"
              , "\n```json\n"
              , printJson Manifest.codec manifest
              , "\n```\n"
              ]
            pure manifest

    FromSpagoDhall -> do
      let spagoDhallPath = Path.concat [ packageDir, "spago.dhall" ]
      Log.notice $ "Package source does not have a purs.json, spago.yaml, or bower.json file, creating one from your spago.dhall file..."
      spagoDhallContent <- Iris.fromAff (Aff.attempt (FS.Aff.readTextFile UTF8 spagoDhallPath)) >>= case _ of
        Left error -> Eff.fail $ "Could not read spago.dhall from path " <> spagoDhallPath <> ": " <> Aff.message error
        Right content -> pure content
      dhallJson <- Iris.fromAff $ Legacy.Manifest.dhallToJson { dhall: spagoDhallContent, cwd: Just packageDir }
      case dhallJson of
        Left err -> Eff.fail $ "Could not convert spago.dhall to JSON: " <> err
        Right json -> case CJ.decode Legacy.Manifest.spagoDhallJsonCodec json of
          Left err -> do
            Log.error $ "Failed to parse spago.dhall JSON: " <> CJ.DecodeError.print err
            Eff.fail $ "Found a spago.dhall file in the package source, but it could not be decoded."
          Right spagoDhall -> case Legacy.Manifest.spagoDhallToPursJson spagoDhall of
            Left err ->
              Eff.fail $ "Could not convert spago.dhall to purs.json manifest: " <> err
            Right { license, description, dependencies } -> do
              let
                manifest = Manifest
                  { name
                  , version
                  , license
                  , location
                  , ref
                  , description
                  , dependencies
                  , includeFiles: Nothing
                  , excludeFiles: Nothing
                  , owners: Nothing
                  }
              Log.notice $ Array.fold
                [ "Converted your spago.dhall into a purs.json manifest to use for publishing:"
                , "\n```json\n"
                , printJson Manifest.codec manifest
                , "\n```\n"
                ]
              pure manifest

  pure { manifest, origin }

-- | Publish a package via the 'publish' operation. If the package has not been
-- | published before then it will be registered and the given version will be
-- | upload. If it has been published before then the existing metadata will be
-- | updated with the new version.
publish :: forall s. Has PublishServices s => FilePath -> PublishData -> Eff s String PublishResult
publish = publishWith NewSubmission

resumePublish :: forall s. Has PublishServices s => FilePath -> PublishData -> Eff s String PublishResult
resumePublish = publishWith Interrupted

data Submission = NewSubmission | Interrupted

publishWith :: forall s. Has PublishServices s => Submission -> FilePath -> PublishData -> Eff s String PublishResult
publishWith submission dhallTypes payload = Temp.withTempDir \tmp -> do
  let printedName = PackageName.print payload.name

  Log.debug $ "Publishing package " <> printedName <> " with payload:\n" <> stringifyJson Operation.publishCodec payload

  Log.debug $ "Verifying metadata..."
  Metadata existingMetadata <- Registry.readMetadata payload.name >>= case _ of
    Nothing -> case payload.location of
      Nothing -> do
        Log.error $ "No existing metadata for " <> printedName <> " and no location provided in payload, cannot publish."
        Eff.fail $ "Cannot register " <> printedName <> " because the payload did not include a 'location' field."
      Just location ->
        pure $ Metadata { location, owners: Nothing, published: Map.empty, unpublished: Map.empty }

    Just metadata -> case payload.location of
      -- The user can add a new version of their package if it comes from
      -- the same location listed in the metadata OR if they do not provide
      -- a location.
      Nothing -> pure metadata
      Just location | (un Metadata metadata).location == location -> pure metadata
      -- Otherwise, if they attempted to re-register the package under a new
      -- location, then they either did not know the package already existed or
      -- they are attempting a transfer. We do not accept transfers over the
      -- unauthenticated API.
      Just location -> do
        Log.error $ Array.fold
          [ "Metadata found for package "
          , printedName
          , " but the location in the payload ("
          , stringifyJson Location.codec location
          , ") is different from the location in the metadata ("
          , stringifyJson Location.codec (un Metadata metadata).location
          , "), which would indicate a package transfer and is therefore disallowed."
          ]

        Eff.fail $ Array.fold
          [ "Cannot register " <> printedName <> " because it has already been registered."
          , " If you want to register your package, please choose a different package name."
          , " If you want to transfer your package to a new location, please submit a transfer operation instead."
          , " Transferring a package is an authenticated operation; make sure you have set the 'owners' key in your manifest."
          ]

  -- We fetch the repo into the temporary directory, returning the full path to
  -- the package directory along with its detected publish time.
  Log.debug "Metadata validated. Fetching package source code..."

  { path: downloadedPackage, published: publishedTime } <- Eff.mapError Source.printFetchError $ Source.fetch tmp existingMetadata.location payload.ref

  Log.debug $ "Package downloaded to " <> downloadedPackage <> ", verifying it contains a src directory..."
  srcPursFiles <- Iris.fromAff (Internal.Path.readPursFiles (Path.concat [ downloadedPackage, "src" ])) >>= case _ of
    Nothing ->
      Eff.fail $ Array.fold
        [ "This package has no PureScript files in its `src` directory. "
        , "All package sources must be in the `src` directory, with any additional "
        , "sources indicated by the `files` key in your manifest."
        ]
    Just files -> pure files

  case existingMetadata.location of
    Git _ -> Eff.fail "Packages can only come from GitHub for now."
    GitHub { subdir: Just subdir } -> Eff.fail $ "Packages cannot yet use the 'subdir' key, but this package specifies a " <> subdir <> " subdir."
    GitHub _ -> pure unit

  { manifest: Manifest receivedManifest, origin: manifestOrigin } <- parseSourceManifest dhallTypes
    { packageDir: downloadedPackage
    , name: payload.name
    , version: payload.version
    , ref: payload.ref
    , location: existingMetadata.location
    }

  -- We trust the manifest for any changes to the 'owners' field, but for all
  -- other fields we trust the registry metadata.
  let metadata = existingMetadata { owners = receivedManifest.owners }
  unless (Operation.Validation.nameMatches (Manifest receivedManifest) payload) do
    Eff.fail $ Array.fold
      [ "The manifest file specifies a package name ("
      , PackageName.print receivedManifest.name
      , ") that differs from the package name submitted to the API ("
      , PackageName.print payload.name
      , "). The manifest and API request must match."
      ]

  unless (receivedManifest.version == payload.version) do
    Eff.fail $ Array.fold
      [ "The manifest file specifies a package version ("
      , Version.print receivedManifest.version
      , ") that differs from the package version submitted to the API ("
      , Version.print payload.version
      , "). The manifest and API request must match."
      ]

  unless (receivedManifest.ref == payload.ref) do
    Eff.fail $ Array.fold
      [ "The manifest file specifies a source ref ("
      , receivedManifest.ref
      , ") that differs from the ref submitted to the API ("
      , payload.ref
      , "). The manifest and API request must match."
      ]

  unless (Operation.Validation.locationMatches (Manifest receivedManifest) (Metadata metadata)) do
    Eff.fail $ Array.fold
      [ "The manifest file specifies a location ("
      , stringifyJson Location.codec receivedManifest.location
      , ") that differs from the location in the registry metadata ("
      , stringifyJson Location.codec metadata.location
      , "). If you would like to change the location of your package you should "
      , "submit a transfer operation."
      ]

  when (Operation.Validation.isMetadataPackage (Manifest receivedManifest)) do
    Eff.fail "The `metadata` package cannot be uploaded to the registry because it is a protected package."

  Log.info "Verifying licenses are consistent among manifest files..."
  validateLicense downloadedPackage receivedManifest.license >>= case _ of
    Nothing -> Log.debug "License validation passed."
    Just err -> Eff.fail $ printLicenseValidationError err

  for_ (Operation.Validation.isNotUnpublished (Manifest receivedManifest) (Metadata metadata)) \info -> do
    Eff.fail $ String.joinWith "\n"
      [ "You tried to upload a version that has been unpublished: " <> Version.print receivedManifest.version
      , ""
      , "```json"
      , printJson Metadata.unpublishedMetadataCodec info
      , "```"
      ]

  let existingPublishedVersion = Operation.Validation.isNotPublished (Manifest receivedManifest) (Metadata metadata)
  existingManifest <- Registry.readManifest receivedManifest.name receivedManifest.version
  for_ existingManifest \manifest ->
    unless (manifest == Manifest receivedManifest) do
      Eff.fail $ String.joinWith "\n"
        [ "Cannot publish " <> formatPackageVersion receivedManifest.name receivedManifest.version <> " because a different manifest already exists in the registry index."
        , ""
        , "Existing manifest:"
        , "```json"
        , printJson Manifest.codec manifest
        , "```"
        , ""
        , "Submitted manifest:"
        , "```json"
        , printJson Manifest.codec (Manifest receivedManifest)
        , "```"
        ]

  -- Metadata, an indexed manifest, and Pursuit docs together form a complete
  -- prior publication. Metadata without a manifest is incomplete and must
  -- continue so the missing registry-index state can be repaired.
  existingPursuitUrl <- case existingPublishedVersion, existingManifest of
    Just _, Just _ -> do
      published <- Pursuit.getPublishedVersions receivedManifest.name
      pure $ Map.lookup receivedManifest.version published
    _, _ -> pure Nothing

  -- Resolve compiler and resolutions. If compiler was not provided,
  -- discover a compatible compiler based on dependencies.
  { compiler, resolutions: validatedResolutions } <- case existingPursuitUrl, existingPublishedVersion of
    -- A complete prior publication has already had its build plan validated.
    -- Reuse its recorded compiler so idempotent requests cannot fail because
    -- today's solver state differs from the state at publication time.
    Just _, Just info -> pure
      { compiler: NonEmptyArray.head info.compilers
      , resolutions: Map.empty
      }
    _, _ -> do
      Log.info "Verifying the package build plan..."
      { compilerIndex } <- Eff.mapError MatrixBuilder.printSnapshotError MatrixBuilder.readMatrixSnapshot
      resolveCompilerAndDeps compilerIndex (Manifest receivedManifest) payload.compiler payload.resolutions
  Log.info $ "Using compiler " <> Version.print compiler

  -- Validate PureScript module names now that we know the compiler.
  -- language-cst-parser only supports syntax back to 0.15.0, so we skip for older compilers.
  when (isNothing existingPursuitUrl) do
    Iris.fromAff (Operation.Validation.validatePursModules srcPursFiles) >>= case _ of
      Left formattedError | compiler < Purs.minLanguageCSTParser -> do
        Log.debug $ "Package failed to parse in validatePursModules: " <> formattedError
        Log.debug $ "Skipping check because package is published with a pre-0.15.0 compiler (" <> Version.print compiler <> ")."
      Left formattedError ->
        Eff.fail $ Array.fold
          [ "This package has either malformed or disallowed PureScript module names "
          , "in its source: "
          , formattedError
          ]
      Right _ ->
        Log.debug "Package contains well-formed .purs files in its src directory."

  let
    reconcileExistingPublication info = do
      let storedPackageDirname = PackageName.print receivedManifest.name <> "-" <> Version.print receivedManifest.version
      let storedTarballPath = Path.concat [ tmp, "stored-" <> storedPackageDirname <> ".tar.gz" ]
      Storage.download receivedManifest.name receivedManifest.version storedTarballPath { hash: info.hash, bytes: info.bytes }
      when (isNothing existingManifest) do
        Tar.extract { cwd: tmp, archive: storedTarballPath }
        storedManifest <- Iris.fromAff (readJsonFile Manifest.codec (Path.concat [ tmp, storedPackageDirname, "purs.json" ])) >>= case _ of
          Left error -> Eff.fail $ "Could not verify the manifest in the existing tarball for " <> formatPackageVersion receivedManifest.name receivedManifest.version <> ": " <> error
          Right manifest -> pure manifest
        unless (storedManifest == Manifest receivedManifest) do
          Eff.fail $ "Cannot resume publishing " <> formatPackageVersion receivedManifest.name receivedManifest.version <> " because its source manifest differs from the manifest in the existing tarball. The published ref may have changed since the first attempt."
      -- Re-issue both Git writes even when the local checkout already contains
      -- them. A failed push can leave a local commit ahead of its remote; the
      -- idempotent write will then retry that push instead of treating local
      -- state as a completed publication.
      Registry.writeMetadata receivedManifest.name (Metadata metadata)
      Registry.writeManifest (Manifest receivedManifest)
      Log.notice "Verified the existing package tarball and reconciled its registry metadata and manifest."

    matrix = { compiler, dependencies: receivedManifest.dependencies, version: receivedManifest.version }
    duplicate = case submission of
      NewSubmission -> { disposition: AlreadyPublished, matrix: Nothing }
      Interrupted -> { disposition: AlreadyPublished, matrix: Just matrix }
    reconciledResult =
      if isNothing existingManifest then
        { disposition: Published, matrix: Just matrix }
      else
        duplicate

  case existingPublishedVersion of
    Just _ | Just url <- existingPursuitUrl -> do
      Log.notice $ Array.fold
        [ "This version is already fully published in registry storage, metadata, the manifest index, and Pursuit: "
        , url
        ]
      pure duplicate

    -- If metadata already contains this version, first reconcile storage and
    -- both Git repositories, then retry any missing Pursuit documentation.
    Just info | compiler < Purs.minPursuitPublish -> do
      reconcileExistingPublication info
      Log.notice $ Array.fold
        [ "This version has already been published to the registry, but the docs have not been "
        , "uploaded to Pursuit. Unfortunately, it is not possible to publish to Pursuit via the "
        , "registry using compiler versions prior to " <> Version.print Purs.minPursuitPublish
        , ". Please try with a later compiler."
        ]
      pure reconciledResult

    Just info -> do
      reconcileExistingPublication info
      Log.notice $ Array.fold
        [ "This version has already been published to the registry, but the docs have not been "
        , "uploaded to Pursuit. Retrying Pursuit publishing..."
        ]
      let installedResolutions = Path.concat [ tmp, ".registry" ]
      buildPlan <- MatrixBuilder.resolutionsToBuildPlan validatedResolutions
      MatrixBuilder.installBuildPlan buildPlan installedResolutions
      compilationResult <- Purs.compile
        { globs: [ "src/**/*.purs", Path.concat [ installedResolutions, "*/src/**/*.purs" ] ]
        , profile: Purs.PackageBuild
        , version: Just compiler
        , cwd: Just downloadedPackage
        }
      case compilationResult of
        Left compileFailure -> do
          let error = MatrixBuilder.printCompilerFailure compiler compileFailure
          Log.error $ "Compilation failed, cannot upload to pursuit: " <> error
          Eff.fail "Cannot publish to Pursuit because this package failed to compile."
        Right _ -> do
          Log.debug "Uploading to Pursuit"
          -- While we have created a manifest from the package source, we
          -- still need to ensure a purs.json file exists for 'purs publish'.
          when (manifestOrigin /= FromPursJson) do
            let packagePursJson = Path.concat [ downloadedPackage, "purs.json" ]
            indexedManifest <- Registry.readManifest receivedManifest.name receivedManifest.version
            case indexedManifest of
              Nothing -> Eff.fail "Version was previously published, but we could not find a purs.json file in the package source, and no existing manifest was found in the registry."
              Just existing -> Iris.fromAff $ writeJsonFile Manifest.codec packagePursJson existing
          publishToPursuit { source: downloadedPackage, compiler, resolutions: validatedResolutions, installedResolutions }
          Log.notice "Successfully uploaded package docs to Pursuit! 🎉 🚀"
          pure reconciledResult

    -- In this case the package version has not been published, so we proceed
    -- with ordinary publishing.
    Nothing -> do
      Log.notice "Verifying unused and/or missing dependencies..."

      -- First we install the resolutions and call 'purs graph' to adjust the
      -- manifest as needed, but we defer compilation until after this check
      -- in case the package manifest and resolutions are adjusted.
      let installedResolutions = Path.concat [ tmp, ".registry" ]
      buildPlan <- MatrixBuilder.resolutionsToBuildPlan validatedResolutions
      MatrixBuilder.installBuildPlan buildPlan installedResolutions

      let srcGlobs = Path.concat [ downloadedPackage, "src", "**", "*.purs" ]
      let depGlobs = Path.concat [ installedResolutions, "*", "src", "**", "*.purs" ]
      let pursGraphCmd = Purs.Graph { globs: [ srcGlobs, depGlobs ] }

      -- We need to use the minimum compiler version that supports 'purs graph'.
      let pursGraphCompiler = if compiler >= Purs.minPursGraph then compiler else Purs.minPursGraph

      -- Path normalization for caching: we replace temporary directory paths
      -- with placeholders so that cache hits work across runs.
      let
        depsPlaceholder = "$DEPS"
        srcPlaceholder = "$SRC"
        normalizePaths =
          String.replaceAll (String.Pattern installedResolutions) (String.Replacement depsPlaceholder)
            >>> String.replaceAll (String.Pattern downloadedPackage) (String.Replacement srcPlaceholder)
        denormalizePaths =
          String.replaceAll (String.Pattern depsPlaceholder) (String.Replacement installedResolutions)
            >>> String.replaceAll (String.Pattern srcPlaceholder) (String.Replacement downloadedPackage)

      -- In this step we run 'purs graph' to get a graph of the package source
      -- and installed dependencies and use that to determine if the manifest
      -- contains any unused or missing dependencies.
      PursGraphCache graphs <- Eff.service @PursGraphCache
      graphKey <- PursGraph <$> buildKey downloadedPackage (Manifest receivedManifest) validatedResolutions pursGraphCompiler
      pursGraphResult <- Cache.get graphs graphKey >>= case _ of
        Just cached -> do
          Log.debug "Using cached purs graph result"
          pure $ map denormalizePaths cached
        Nothing -> do
          Log.debug "No cached purs graph, running purs graph..."
          result <- Iris.fromAff (Purs.callCompiler { command: pursGraphCmd, version: Just pursGraphCompiler, cwd: Nothing })
          case result of
            Right graph -> Cache.put graphs graphKey (Right (normalizePaths graph))
            Left _ -> pure unit
          pure result

      case pursGraphResult of
        Left err -> case err of
          UnknownError str -> Eff.fail str
          MissingCompiler -> Eff.fail $ "Missing compiler " <> Version.print pursGraphCompiler
          CompilationError errs -> do
            Log.warn $ Array.fold
              [ "Failed to discover unused dependencies because purs graph failed:\n"
              , Purs.printCompilerErrors errs
              ]
        -- The purs graph command will fail if the source code uses syntax
        -- before the oldest usable purs graph compiler (ie. 0.14.0). In
        -- this case we simply accept the dependencies as-is, even though
        -- they could technically violate Registry rules around missing and
        -- unused dependencies. This only affects old packages and we know
        -- they compile, so we've decided it's an acceptable exception.
        Right output -> case JSON.parse output of
          Left parseErr -> Eff.fail $ "Failed to parse purs graph output as JSON while finding unused dependencies: " <> parseErr
          Right json -> case CJ.decode PursGraph.pursGraphCodec json of
            Left decodeErr -> Eff.fail $ "Failed to decode JSON from purs graph output while finding unused dependencies: " <> CJ.DecodeError.print decodeErr
            Right graph -> do
              Log.debug "Got a valid graph of source and dependencies."
              let
                pathParser path = map _.name $ case String.stripPrefix (String.Pattern installedResolutions) path of
                  Just trimmed -> parseModulePath trimmed
                  Nothing -> case String.stripPrefix (String.Pattern downloadedPackage) path of
                    Just _ -> Right { name: receivedManifest.name, version: receivedManifest.version }
                    Nothing -> Left $ "Failed to parse module path " <> path <> " because it is not in the package source or installed dependencies."

              case Operation.Validation.noTransitiveOrMissingDeps (Manifest receivedManifest) graph pathParser of
                -- Association failures should always throw
                Left (Left assocErrors) ->
                  Eff.fail $ Array.fold
                    [ "Failed to validate unused / missing dependencies because modules could not be associated with package names:"
                    , flip NonEmptyArray.foldMap1 assocErrors \{ error, module: ModuleName moduleName, path } ->
                        "\n  - " <> moduleName <> " (" <> path <> "): " <> error
                    ]

                Left (Right depError) ->
                  Eff.fail $ "Failed to validate unused / missing dependencies: " <> Operation.Validation.printValidateDepsError depError

                Right _ ->
                  pure unit

      -- Now that we've verified the package we can write the manifest to the
      -- source directory. We always write this so the tarball contains purs.json.
      let packagePursJson = Path.concat [ downloadedPackage, "purs.json" ]
      Iris.fromAff $ writeJsonFile Manifest.codec packagePursJson (Manifest receivedManifest)

      Log.info "Creating packaging directory"
      let packageDirname = PackageName.print receivedManifest.name <> "-" <> Version.print receivedManifest.version
      let packageSource = Path.concat [ tmp, packageDirname ]
      Iris.fromAff $ FS.Extra.ensureDirectory packageSource
      -- We copy over all files that are always included (ie. src dir, purs.json file),
      -- and any files the user asked for via the 'files' key, and remove all files
      -- that should never be included (even if the user asked for them).
      copyPackageSourceFiles { includeFiles: receivedManifest.includeFiles, excludeFiles: receivedManifest.excludeFiles, source: downloadedPackage, destination: packageSource }
      Iris.fromAff $ removeIgnoredTarballFiles packageSource

      -- Now that we have the package source contents we can verify we can compile
      -- the package with exactly what is going to be uploaded.
      Log.notice $ Array.fold
        [ "Verifying package compiles using compiler "
        , Version.print compiler
        , " and resolutions:\n"
        , "```json\n"
        , printJson (Internal.Codec.packageMap Version.codec) validatedResolutions
        , "\n```"
        ]

      -- Check compiler cache before compiling - if we have a cached successful
      -- compilation with the same manifest/resolutions/compiler, skip compilation.
      let manifest = Manifest receivedManifest
      CompilerCache compilations <- Eff.service @CompilerCache
      key <- Compilation <$> buildKey packageSource manifest validatedResolutions compiler
      Cache.get compilations key >>= case _ of
        Just { result: Right _ } -> do
          Log.debug "Using cached successful compilation, skipping compilation step"
        _ -> do
          compilationResult <- Purs.compile
            { globs: [ Path.concat [ packageSource, "src/**/*.purs" ], Path.concat [ installedResolutions, "*/src/**/*.purs" ] ]
            , profile: Purs.PackageBuild
            , version: Just compiler
            , cwd: Just tmp
            }

          case compilationResult of
            Left compileFailure -> do
              let error = MatrixBuilder.printCompilerFailure compiler compileFailure
              Eff.fail $ "Publishing failed due to a compiler error:\n\n" <> error
            Right _ -> do
              -- Cache the successful compilation so findAllCompilers can reuse it
              Cache.put compilations key { target: compiler, result: Right unit }
              pure unit

      Log.notice "Package source is verified! Packaging tarball and uploading to the storage backend..."
      let tarballName = packageDirname <> ".tar.gz"
      let tarballPath = Path.concat [ tmp, tarballName ]
      Tar.create { cwd: tmp, folderName: packageDirname }

      Log.info "Tarball created. Verifying its size..."
      bytes <- Iris.fromAff $ map FS.Stats.size $ FS.Aff.stat tarballPath
      for_ (Operation.Validation.validateTarballSize bytes) case _ of
        Operation.Validation.ExceedsMaximum maxPackageBytes ->
          Eff.fail $ "Package tarball is " <> show bytes <> " bytes, which exceeds the maximum size of " <> show maxPackageBytes <> " bytes."
        Operation.Validation.WarnPackageSize maxWarnBytes ->
          Log.notice $ "WARNING: Package tarball is " <> show bytes <> "bytes, which exceeds the warning threshold of " <> show maxWarnBytes <> " bytes."

      -- If a package has under ~30 bytes it's about guaranteed that packaging the
      -- tarball failed. This can happen if the system running the API has a non-
      -- GNU tar installed, for example.
      let minBytes = 30.0
      when (bytes < minBytes) do
        Eff.fail $ "Package tarball is only " <> Number.Format.toString bytes <> " bytes, which indicates the source was not correctly packaged."

      hash <- Iris.fromAff $ Sha256.hashFile tarballPath
      Log.info $ "Tarball size of " <> show bytes <> " bytes is acceptable."
      Log.info $ "Tarball hash: " <> Sha256.print hash

      Eff.attempt (Storage.upload receivedManifest.name receivedManifest.version tarballPath) >>= case _ of
        Right _ -> pure unit
        Left uploadError -> do
          Eff.attempt (Storage.query receivedManifest.name) >>= case _ of
            Right storedVersions | Set.member receivedManifest.version storedVersions -> do
              let storedTarballPath = tarballPath <> ".stored"
              Eff.attempt (Storage.download receivedManifest.name receivedManifest.version storedTarballPath { hash, bytes }) >>= case _ of
                Left error ->
                  Eff.fail $ "Cannot resume publishing " <> formatPackageVersion receivedManifest.name receivedManifest.version <> " because the existing tarball in storage could not be verified against the package source: " <> error
                Right _ ->
                  Log.info $ "Verified that the existing tarball for " <> formatPackageVersion receivedManifest.name receivedManifest.version <> " matches the package source; reusing it."
            _ -> Eff.fail uploadError
      Log.debug $ "Adding the new version " <> Version.print receivedManifest.version <> " to the package metadata file."
      -- NOTE: The `ref` field is DEPRECATED and will be removed after 2027-01-31.
      -- We always write `Just ""` for backwards compatibility with older package managers.
      let newPublishedVersion = { hash, compilers: NonEmptyArray.singleton compiler, publishedTime, bytes, ref: Just "" }
      let newMetadata = metadata { published = Map.insert receivedManifest.version newPublishedVersion metadata.published }

      Registry.writeMetadata receivedManifest.name (Metadata newMetadata)
      Log.notice "Successfully uploaded package to the registry! 🎉 🚀"

      -- We write to the registry index if possible. If this fails, the packaging
      -- team should manually insert the entry.
      Log.debug "Adding the new version to the registry index"
      Registry.writeManifest manifest

      Log.debug "Uploading package documentation to Pursuit"
      if compiler >= Purs.minPursuitPublish then
        -- TODO: We must use the 'downloadedPackage' instead of 'packageSource'
        -- because Pursuit requires a git repository, and our tarball directory
        -- is not one. This should be changed once Pursuit no longer needs git.
        Eff.attempt (publishToPursuit { source: downloadedPackage, compiler, resolutions: validatedResolutions, installedResolutions }) >>= case _ of
          Left publishErr -> do
            Log.error publishErr
            Log.notice $ "Failed to publish package docs to Pursuit: " <> publishErr
          Right _ ->
            Log.notice "Successfully uploaded package docs to Pursuit! 🎉 🚀"
      else
        Log.notice $ Array.fold
          [ "Skipping Pursuit publishing because this package was published with a pre-0.14.7 compiler ("
          , Version.print compiler
          , "). If you want to publish documentation, please try again with a later compiler."
          ]

      pure { disposition: Published, matrix: Just matrix }

validateResolutions :: forall s. Manifest -> Map PackageName Version -> Eff s String Unit
validateResolutions manifest resolutions = do
  let unresolvedDependencies = Operation.Validation.getUnresolvedDependencies manifest resolutions
  unless (Array.null unresolvedDependencies) do
    let
      { fail: missingPackages, success: incorrectVersions } = partitionEithers unresolvedDependencies

      printPackageRange (name /\ range) = Array.fold
        [ "`"
        , PackageName.print name
        , "` in range `"
        , Range.print range
        , "`"
        ]

      missingPackagesError = do
        guard (not Array.null missingPackages)
        pure
          $ String.joinWith "\n  - "
          $ Array.cons "The build plan is missing dependencies that are listed in the manifest:"
          $ map printPackageRange missingPackages

      printPackageVersion (name /\ range /\ version) = Array.fold
        [ "`"
        , PackageName.print name
        , "@"
        , Version.print version
        , "` does not satisfy range `"
        , Range.print range
        , "`"
        ]

      incorrectVersionsError = do
        guard (not Array.null incorrectVersions)
        pure
          $ String.joinWith "\n  - "
          $ Array.cons "The build plan provides dependencies at versions outside the range listed in the manifest:"
          $ map printPackageVersion incorrectVersions

    Eff.fail $ String.joinWith "\n\n" $ Array.catMaybes
      [ Just "All dependencies from the manifest must be in the build plan at valid versions."
      , missingPackagesError
      , incorrectVersionsError
      ]

type FindAllCompilersResult =
  { failed :: Map Version (Either SolverErrors CompilerFailure)
  , succeeded :: Set Version
  }

-- | Find all compilers that can compile the package source code and installed
-- | resolutions from the given array of compilers.
findAllCompilers
  :: forall s
   . Has (RegistryRead & Download & CompilerCache & Log) s
  => { source :: FilePath, manifest :: Manifest, compilers :: NonEmptyArray Version }
  -> Eff s String FindAllCompilersResult
findAllCompilers { source, manifest, compilers } = do
  CompilerCache compilations <- Eff.service @CompilerCache
  { compilerIndex } <- Eff.mapError MatrixBuilder.printSnapshotError MatrixBuilder.readMatrixSnapshot
  checkedCompilers <- for compilers \target -> do
    Log.debug $ "Trying compiler " <> Version.print target
    case Solver.solveWithCompiler (Range.exact target) compilerIndex (un Manifest manifest).dependencies of
      Left solverErrors -> do
        Log.info $ "Failed to solve with compiler " <> Version.print target
        pure $ Left $ Tuple target (Left solverErrors)
      Right (Tuple compiler resolutions) -> do
        Log.debug $ "Solved with compiler " <> Version.print target <> " and got resolutions:\n" <> printJson (Internal.Codec.packageMap Version.codec) resolutions
        when (compiler /= target) do
          Eff.fail $ Array.fold
            [ "Produced a compiler-derived build plan that selects a compiler ("
            , Version.print compiler
            , ") that differs from the target compiler ("
            , Version.print target
            , ")."
            ]
        key <- Compilation <$> buildKey source manifest resolutions target
        Cache.get compilations key >>= case _ of
          Nothing -> do
            Log.debug $ "No cached compilation, compiling with compiler " <> Version.print target
            result <- Temp.withTempDir \workdir -> do
              let installed = Path.concat [ workdir, ".registry" ]
              Iris.fromAff $ FS.Extra.ensureDirectory installed
              buildPlanForCompiler <- MatrixBuilder.resolutionsToBuildPlan resolutions
              MatrixBuilder.installBuildPlan buildPlanForCompiler installed
              Purs.compile
                { globs: [ Path.concat [ source, "src/**/*.purs" ], Path.concat [ installed, "*/src/**/*.purs" ] ]
                , profile: Purs.PackageBuild
                , version: Just target
                , cwd: Just workdir
                }
            case result of
              Left err -> do
                Log.info $ "Compilation failed with compiler " <> Version.print target <> ":\n" <> MatrixBuilder.printCompilerFailure target err
              Right _ -> do
                Log.debug $ "Compilation succeeded with compiler " <> Version.print target
            Cache.put compilations key { target, result: map (const unit) result }

            pure $ bimap (Tuple target <<< Right) (const target) result
          Just { result } ->
            pure $ bimap (Tuple target <<< Right) (const target) result

  let results = partitionEithers $ NonEmptyArray.toArray checkedCompilers
  pure { failed: Map.fromFoldable results.fail, succeeded: Set.fromFoldable results.success }

-- | Parse the name and version from a path to a module installed in the standard
-- | form: '<package-name>-<x.y.z>...'
parseModulePath :: FilePath -> Either String { name :: PackageName, version :: Version }
parseModulePath path = do
  packageVersion <- lmap Parsing.parseErrorMessage $ Parsing.runParser path do
    _ <- Parsing.Combinators.optional (Parsing.Combinators.try (Parsing.String.string Path.sep))
    Tuple packageVersionChars _ <- Parsing.Combinators.Array.manyTill_ Parsing.String.anyChar (Parsing.String.string Path.sep)
    pure $ String.CodeUnits.fromCharArray (Array.fromFoldable packageVersionChars)

  -- Then we can drop everything after the last hyphen (the
  -- version number) and join the rest back together.
  case NonEmptyArray.fromArray $ String.split (String.Pattern "-") packageVersion of
    Nothing -> Left $ "Could not parse package name and version from install path: " <> path
    Just separated -> do
      let packageString = String.joinWith "-" (NonEmptyArray.dropEnd 1 separated)
      name <- PackageName.parse packageString
      let versionString = NonEmptyArray.last separated
      version <- Version.parse versionString
      pure { name, version }

type PublishToPursuit =
  { source :: FilePath
  , compiler :: Version
  , resolutions :: Map PackageName Version
  , installedResolutions :: FilePath
  }

-- | Publishes a package to Pursuit.
-- |
-- | Requires compiler version >= 'Purs.minPursuitPublish' (0.14.7).
publishToPursuit
  :: forall s
   . Has (Pursuit & Log) s
  => PublishToPursuit
  -> Eff s String Unit
publishToPursuit { source, compiler, resolutions, installedResolutions } = Temp.withTempDir \tmp -> do
  Log.debug "Generating a resolutions file"

  when (compiler < Purs.minPursuitPublish) do
    Eff.fail $ "Cannot publish to Pursuit because this package was published with a pre-0.14.7 compiler (" <> Version.print compiler <> "). If you want to publish documentation, please try again with a later compiler."

  let
    resolvedPaths = formatPursuitResolutions { resolutions, installedResolutions }
    resolutionsFilePath = Path.concat [ tmp, "resolutions.json" ]

  Iris.fromAff $ writeJsonFile pursuitResolutionsCodec resolutionsFilePath resolvedPaths

  -- The 'purs publish' command requires a clean working tree, but it isn't
  -- guaranteed that packages have an adequate .gitignore file. So we stash
  -- stash changes made during the publishing process before calling publish.
  -- https://git-scm.com/docs/gitignore
  Log.debug "Adding output and purs.json to local git excludes..."
  Iris.fromAff $ FS.Aff.appendTextFile UTF8 (Path.concat [ source, ".git", "info", "exclude" ]) (String.joinWith "\n" [ "output", "purs.json" ])

  -- NOTE: The compatibility version of purs publish appends 'purescript-' to the
  -- package name in the manifest file:
  -- https://github.com/purescript/purescript/blob/a846892d178d3c9c76c162ca39b9deb6fad4ec8e/src/Language/PureScript/Publish/Registry/Compat.hs#L19
  --
  -- The resulting documentation will all use purescript- prefixes in keeping
  -- with the format used by Pursuit in PureScript versions at least up to 0.16
  compilerOutput <- Iris.fromAff $ Purs.callCompiler
    { command: Purs.Publish { resolutions: resolutionsFilePath }
    , version: Just compiler
    , cwd: Just source
    }

  publishJson <- case compilerOutput of
    Left error ->
      Eff.fail $ MatrixBuilder.printCompilerFailure compiler error
    Right publishResult -> do
      -- The output contains plenty of diagnostic lines, ie. "Compiling ..."
      -- but we only want the final JSON payload.
      let lines = String.split (String.Pattern "\n") publishResult
      case Array.last lines of
        Nothing -> Eff.fail "Publishing failed because of an unexpected compiler error. cc @purescript/packaging"
        Just jsonString -> case JSON.parse jsonString of
          Left err -> Eff.fail $ String.joinWith "\n"
            [ "Failed to parse output of publishing. cc @purescript/packaging"
            , "```"
            , err
            , "```"
            ]
          Right json ->
            pure json

  Eff.mapError (append "Could not publish your package to Pursuit because an error was encountered (cc: @purescript/packaging): ") (Pursuit.publish publishJson)

type PursuitResolutions = Map RawPackageName { version :: Version, path :: FilePath }

pursuitResolutionsCodec :: CJ.Codec PursuitResolutions
pursuitResolutionsCodec = rawPackageNameMapCodec $ CJ.named "Resolution" $ CJ.Record.object { version: Version.codec, path: CJ.string }

-- Resolutions format: https://github.com/purescript/purescript/pull/3565
--
-- Note: This interfaces with Pursuit, and therefore we must add purescript-
-- prefixes to all package names for compatibility with the Bower naming format.
formatPursuitResolutions :: { resolutions :: Map PackageName Version, installedResolutions :: FilePath } -> PursuitResolutions
formatPursuitResolutions { resolutions, installedResolutions } =
  Map.fromFoldable do
    Tuple name version <- Map.toUnfoldable resolutions
    let
      bowerPackageName = RawPackageName ("purescript-" <> PackageName.print name)
      packagePath = Path.concat [ installedResolutions, PackageName.print name <> "-" <> Version.print version ]
    [ Tuple bowerPackageName { path: packagePath, version } ]

-- | Copy files from the package source directory to the destination directory
-- | for the tarball. This will copy all always-included files as well as files
-- | provided by the user via the `files` key.
-- | Finally, it removes any files specified in the globs behind the `excludeFiles` key.
copyPackageSourceFiles
  :: forall s
   . Has Log s
  => { includeFiles :: Maybe (NonEmptyArray NonEmptyString)
     , excludeFiles :: Maybe (NonEmptyArray NonEmptyString)
     , source :: FilePath
     , destination :: FilePath
     }
  -> Eff s String Unit
copyPackageSourceFiles { includeFiles, excludeFiles, source, destination } = do
  Log.debug $ "Copying package source files from " <> source <> " to " <> destination

  userExcludeFiles <- case excludeFiles of
    Nothing -> pure []
    Just nonEmptyGlobs -> do
      let globs = map NonEmptyString.toString $ NonEmptyArray.toArray nonEmptyGlobs
      { succeeded, failed } <- Iris.fromAff $ FastGlob.match source globs
      -- Since we will only subtract the excluded globs we can safely ignore the failed globs
      Log.warn $ "The following paths matched by globs in the 'exclude' key are outside your package directory: " <> String.joinWith ", " failed
      case validateNoExcludedObligatoryFiles succeeded of
        Right _ -> pure succeeded
        Left removedObligatoryFiles -> do
          Log.warn $ "The following paths matched by globs in the 'excludeFiles' key will be included in the tarball and cannot be excluded: " <> String.joinWith ", " (NonEmptySet.toUnfoldable removedObligatoryFiles)
          pure $ succeeded Array.\\ NonEmptySet.toUnfoldable removedObligatoryFiles

  userFiles <- case includeFiles of
    Nothing -> pure []
    Just nonEmptyGlobs -> do
      let globs = map NonEmptyString.toString $ NonEmptyArray.toArray nonEmptyGlobs
      { succeeded, failed } <- Iris.fromAff $ FastGlob.match source globs
      let succeededAndNotExcluded = succeeded Array.\\ userExcludeFiles

      unless (Array.null failed) do
        Eff.fail $ String.joinWith " "
          [ "Some paths matched by globs in the 'includeFiles' key are outside your package directory."
          , "Please ensure globs only match within your package directory, including symlinks."
          ]

      case NonEmptyArray.fromArray (Array.filter (Regex.test Internal.Path.pursFileExtensionRegex) succeededAndNotExcluded) of
        Nothing -> pure unit
        Just matches -> do
          let fullPaths = map (\path -> Path.concat [ source, path ]) matches
          Iris.fromAff (Operation.Validation.validatePursModules fullPaths) >>= case _ of
            Left formattedError ->
              Eff.fail $ "Some PureScript modules listed in the 'includeFiles' section of your manifest contain malformed or disallowed module names." <> formattedError
            Right _ ->
              pure unit

      pure succeeded

  includedFiles <- Iris.fromAff $ FastGlob.match source includedGlobs
  includedInsensitiveFiles <- Iris.fromAff $ FastGlob.match' source includedInsensitiveGlobs { caseSensitive: false }

  let filesToCopy = (userFiles <> includedFiles.succeeded <> includedInsensitiveFiles.succeeded) Array.\\ userExcludeFiles
  let makePaths path = { from: Path.concat [ source, path ], to: Path.concat [ destination, path ], preserveTimestamps: true }

  case map makePaths filesToCopy of
    [] -> Log.warn "No files found in copyPackageSourceFiles to copy to the packaging directory."
    xs -> do
      Log.debug $ Array.fold
        [ "Found files to copy:"
        , Array.foldMap (\{ from, to } -> "\n  - " <> from <> " to " <> to) xs
        ]
      Iris.fromAff $ traverse_ FS.Extra.copy xs

-- | We always ignore some files and directories when packaging a tarball, such
-- | as common version control directories, even if a user has explicitly opted
-- | in to those files with the 'files' key.
-- |
-- | See also:
-- | https://docs.npmjs.com/cli/v8/configuring-npm/package-json#files
removeIgnoredTarballFiles :: forall m. MonadAff m => FilePath -> m Unit
removeIgnoredTarballFiles path = do
  globMatches <- FastGlob.match' path ignoredGlobs { caseSensitive: false }
  for_ (ignoredDirectories <> ignoredFiles <> globMatches.succeeded) \match ->
    FS.Extra.remove (Path.concat [ path, match ])

jsonToDhallManifest :: FilePath -> String -> Aff (Either String String)
jsonToDhallManifest dhallTypes jsonStr = do
  let cmd = "json-to-dhall"
  -- Dhall requires that the path begin with './', but joining paths together with Node
  -- will remove the './' prefix. We need to manually append this to the relative path.
  let args = [ "--records-loose", "--unions-strict", Path.concat [ dhallTypes, "v1", "Manifest.dhall" ] ]
  result <- Process.runWithInput (Just jsonStr) cmd args Nothing
  pure case result.exit of
    Normally 0 -> Right jsonStr
    _ -> Left result.stderr

getPacchettiBotti :: String -> Owner
getPacchettiBotti publicKey = Owner
  { id: Just pacchettibottiEmail
  , keytype: pacchettibottiKeyType
  , public: publicKey
  }

packagingTeam :: Team
packagingTeam = { org: "purescript", team: "packaging" }

type CompilationResult = { target :: Version, result :: Either CompilerFailure Unit }

newtype Compilation = Compilation String
newtype CompilerCache = CompilerCache (Cache Compilation CompilationResult)

instance CacheKey Compilation CompilationResult where
  keyId (Compilation key) = "Compilation__" <> key

instance FsEncodable Compilation CompilationResult where
  encoding _ = Cache.json $ CJ.named "FindAllCompilersResult" $ CJ.Record.object
    { target: Version.codec
    , result: CJ.Common.either Purs.compilerFailureCodec CJ.null
    }

newtype PursGraph = PursGraph String
newtype PursGraphCache = PursGraphCache (Cache PursGraph (Either CompilerFailure String))

instance CacheKey PursGraph (Either CompilerFailure String) where
  keyId (PursGraph key) = "PursGraph__" <> key

instance FsEncodable PursGraph (Either CompilerFailure String) where
  encoding _ = Cache.json $ CJ.Common.either Purs.compilerFailureCodec CJ.string

-- Graph reads the checkout, while compilation reads the filtered package.
-- Fingerprint each tree separately, including FFI files and relative paths.
buildKey :: forall s. FilePath -> Manifest -> Map PackageName Version -> Version -> Eff s String String
buildKey root (Manifest manifest) resolutions compiler = do
  { succeeded, failed } <- Iris.fromAff $ FastGlob.match' root [ "src/**/*" ] { include: FastGlob.FilesOnly }
  unless (Array.null failed) $ Eff.fail "Cannot cache sources outside the package directory."
  files <- for (Array.sort succeeded) \path -> do
    hash <- Iris.fromAff $ Sha256.hashFile (Path.concat [ root, path ])
    pure [ path, Sha256.print hash ]
  let inputs = [ formatPackageVersion manifest.name manifest.version, Version.print compiler, stringifyJson (Internal.Codec.packageMap Version.codec) resolutions, stringifyJson (CJ.array (CJ.array CJ.string)) files ]
  Sha256.print <$> Eff.liftEffect (Sha256.hashString $ stringifyJson (CJ.array CJ.string) inputs)

-- | Errors that can occur when validating license consistency
data LicenseValidationError = LicenseMismatch { manifest :: License, detected :: Array License }

derive instance Eq LicenseValidationError

printLicenseValidationError :: LicenseValidationError -> String
printLicenseValidationError = case _ of
  LicenseMismatch licenses -> Array.fold
    [ "License mismatch: The manifest specifies license '"
    , License.print licenses.manifest
    , "' but the following license(s) were detected in your repository: "
    , String.joinWith ", " (map License.print licenses.detected)
    , ". Please ensure your manifest license accurately represents all licenses "
    , "in your repository. If multiple licenses apply, join them using SPDX "
    , "conjunctions (e.g., 'MIT AND Apache-2.0' or 'MIT OR Apache-2.0')."
    ]

-- | Validate that the license in the manifest is consistent with licenses
-- | detected in the repository (LICENSE file, package.json, bower.json).
-- |
-- | This check ensures that the SPDX identifier asserted in the package
-- | manifest accurately represents the licenses present in the repository.
-- | If multiple distinct licenses are detected, they must all be represented
-- | in the manifest license (e.g., joined with AND or OR).
validateLicense :: forall s e. Has Log s => FilePath -> License -> Eff s e (Maybe LicenseValidationError)
validateLicense packageDir manifestLicense = do
  Log.debug "Detecting licenses from repository files..."
  detected <- Iris.fromAff $ Licensee.detect packageDir
  case detected of
    Left err -> do
      Log.warn $ "License detection failed, relying on manifest: " <> err
      pure Nothing
    Right detectedStrings -> do
      let
        -- Best effort: keep detected licenses that parse, which canonicalizes
        -- deprecated IDs when possible and preserves recognized ambiguous
        -- deprecated IDs for validation.
        parsedLicenses :: Array License
        parsedLicenses =
          detectedStrings # Array.mapMaybe (hush <<< License.parse)

      Log.debug $ "Detected licenses: " <> String.joinWith ", " detectedStrings

      if Array.null parsedLicenses then do
        Log.debug "No licenses detected from repository files, nothing to validate."
        pure Nothing
      else do
        let
          manifestIds = License.extractIds manifestLicense
          manifestIdSet = Set.fromFoldable manifestIds

          -- A detected license is covered if all its IDs are in the manifest IDs
          isCovered :: License -> Boolean
          isCovered license =
            License.extractIds license # Array.all \id ->
              Set.member id manifestIdSet

          uncoveredLicenses :: Array License
          uncoveredLicenses = Array.filter (not <<< isCovered) parsedLicenses

        if Array.null uncoveredLicenses then do
          Log.debug "All detected licenses are covered by the manifest license."
          pure Nothing
        else do
          Log.warn $ Array.fold
            [ "License mismatch detected: manifest has '"
            , License.print manifestLicense
            , "' but detected "
            , String.joinWith ", " (map License.print parsedLicenses)
            ]
          pure $ Just $ LicenseMismatch { manifest: manifestLicense, detected: uncoveredLicenses }
