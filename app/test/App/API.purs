module Test.Registry.App.API (spec) where

import Registry.App.Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (traverse_)
import Data.Map as Map
import Data.Set as Set
import Data.String as String
import Data.String.NonEmpty as NonEmptyString
import Data.String.Pattern (Pattern(..), Replacement(..))
import Effect.Aff as Aff
import Effect.Ref as Ref
import Iris.Effect (class Has, type (&))
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.API.V1 as V1
import Registry.App.API (LicenseValidationError(..), validateLicense)
import Registry.App.API as API
import Registry.App.Effect.Pursuit as Pursuit
import Registry.App.Effect.Registry (RegistryRead(..))
import Registry.App.Effect.Registry as Registry
import Registry.App.Effect.Storage (Storage)
import Registry.App.Effect.Storage as Storage
import Registry.App.Iris.Aff as Iris
import Registry.App.Legacy.Types (RawPackageName(..))
import Registry.Constants as Constants
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.FastGlob as FastGlob
import Registry.Foreign.Tmp as Tmp
import Registry.License as License
import Registry.Location (Location(..))
import Registry.Operation (PublishData)
import Registry.PackageName as PackageName
import Registry.Test.Assert as Assert
import Registry.Test.Assert.Eff as Test.Eff
import Registry.Test.Utils as Utils
import Registry.Version as Version
import Test.Spec as Spec

-- | The environment accessible to each assertion in the test suite, derived
-- | from the fixtures.
-- |
-- | `failurePlan` is shared by the effect mocks and consumed in order as its
-- | matching operations run. This lets a test observe each partial state while
-- | retrying against the same environment without special production code.
type PipelineEnv =
  { workdir :: FilePath
  , dhallTypes :: FilePath
  , failurePlan :: Ref (Array Test.Eff.TestFailure)
  , metadata :: Ref (Map PackageName Metadata)
  , initialMetadata :: Map PackageName Metadata
  , index :: Ref ManifestIndex
  , initialIndex :: ManifestIndex
  , storageDir :: FilePath
  , githubDir :: FilePath
  }

effectName :: PackageName
effectName = Utils.unsafePackageName "effect"

effectVersion :: Version
effectVersion = Utils.unsafeVersion "4.0.0"

effectPublishArgs :: PublishData
effectPublishArgs =
  { compiler: Just $ Utils.unsafeVersion "0.15.10"
  , location: Just $ GitHub { owner: "purescript", repo: "purescript-effect", subdir: Nothing }
  , name: effectName
  , ref: "v4.0.0"
  , version: effectVersion
  , resolutions: Nothing
  }

expectPublishFailure :: forall s. Has API.PublishServices s => FilePath -> String -> Eff s String Unit
expectPublishFailure dhallTypes expected = do
  Eff.attempt (API.publish dhallTypes effectPublishArgs) >>= case _ of
    Left error | String.contains (Pattern expected) error -> pure unit
    Left error -> Eff.fail $ "Expected a publish error containing '" <> expected <> "' but got: " <> error
    Right _ -> Eff.fail $ "Expected publishing to fail with '" <> expected <> "'."

assertPublicationState
  :: forall s
   . Has (RegistryRead & Storage) s
  => PackageName
  -> Version
  -> { manifest :: Boolean, metadata :: Boolean, storage :: Boolean }
  -> Eff s String Unit
assertPublicationState name version expected = do
  storedVersions <- Storage.query name
  maybeMetadata <- Registry.readMetadata name
  maybeManifest <- Registry.readManifest name version
  let
    actualStorage = Set.member version storedVersions
    actualMetadata = case maybeMetadata of
      Nothing -> false
      Just (Metadata { published }) -> Map.member version published
    actualManifest = isJust maybeManifest
  unless (actualStorage == expected.storage) do
    Eff.fail $ "Expected storage presence to be " <> show expected.storage <> " but got " <> show actualStorage
  unless (actualMetadata == expected.metadata) do
    Eff.fail $ "Expected metadata presence to be " <> show expected.metadata <> " but got " <> show actualMetadata
  unless (actualManifest == expected.manifest) do
    Eff.fail $ "Expected manifest presence to be " <> show expected.manifest <> " but got " <> show actualManifest

resetPublicationState :: PipelineEnv -> Aff Unit
resetPublicationState env = do
  FS.Extra.remove $ Path.concat [ env.storageDir, "effect-4.0.0.tar.gz" ]
  liftEffect do
    Ref.write [] env.failurePlan
    Ref.write env.initialMetadata env.metadata
    Ref.write env.initialIndex env.index

spec :: Spec.Spec Unit
spec = do
  Spec.describe "Verifies build plans" do
    checkBuildPlanToResolutions

  Spec.describe "Parses source manifests" do
    parseSourceManifestSpec

  Spec.describe "Validates licenses match" do
    licenseValidation

  Spec.describe "Includes correct files in tarballs" do
    removeIgnoredTarballFiles
    copySourceFiles

  Spec.describe "API pipelines run correctly" $ Spec.around withCleanEnv do
    Spec.it "Publish a package successfully" \env -> do
      Test.Eff.runPublishMock env do
        -- We'll publish effect@4.0.0 from the fixtures/github-packages
        -- directory, which has a bower.json manifest.
        let { name, version } = effectPublishArgs
        void $ API.publish env.dhallTypes effectPublishArgs

        -- Then, we can check that it did make it to "Pursuit" as expected
        versions <- Pursuit.getPublishedVersions name
        unless (Map.member version versions) do
          Eff.fail $ "Expected " <> formatPackageVersion name version <> " to be published to Pursuit."

        assertPublicationState name version { storage: true, metadata: true, manifest: true }

        -- We should verify the resulting metadata file is correct
        Metadata effectMetadata <- Registry.readMetadata name >>= case _ of
          Nothing -> Eff.fail $ "Expected " <> PackageName.print name <> " to be in metadata."
          Just m -> pure m

        case Map.lookup version effectMetadata.published of
          Nothing -> Eff.fail $ "Expected " <> formatPackageVersion name version <> " to be in metadata."
          Just published -> do
            let many' = NonEmptyArray.toArray published.compilers
            -- Only 0.15.10 is expected because prelude only has 0.15.10 in metadata,
            -- so the solver cannot find a solution for 0.15.11
            let expected = map Utils.unsafeVersion [ "0.15.10" ]
            unless (many' == expected) do
              Eff.fail $ "Expected " <> formatPackageVersion name version <> " to have a compiler matrix of " <> Utils.unsafeStringify (map Version.print expected) <> " but got " <> Utils.unsafeStringify (map Version.print many')

        -- Finally, publishing the same package again is an idempotent success.
        API.publish env.dhallTypes effectPublishArgs >>= case _ of
          { disposition: V1.AlreadyPublished, matrix: Nothing } -> pure unit
          _ -> Eff.fail $ "Expected publishing " <> formatPackageVersion name version <> " twice to report an already-published disposition without matrix follow-up."
        API.resumePublish env.dhallTypes effectPublishArgs >>= case _ of
          { disposition: V1.AlreadyPublished, matrix: Just plan } | plan.version == version && Just plan.compiler == effectPublishArgs.compiler -> pure unit
          _ -> Eff.fail "Expected a reset job to resume scheduling for the published version."

    Spec.it "checks a supplied build plan without reading the entire registry" \env -> do
      let
        supplied version = effectPublishArgs
          { resolutions = Just $ Map.singleton (Utils.unsafePackageName "prelude") (Utils.unsafeVersion version) }
        noSnapshot (RegistryRead ops) = RegistryRead ops
          { readAllMetadata = Eff.fail "Unexpected metadata scan"
          , readManifestSnapshot = Eff.fail "Unexpected manifest scan"
          }
      Test.Eff.runPublishMock env $ Eff.local noSnapshot do
        Eff.attempt (API.publish env.dhallTypes (supplied "6.0.2")) >>= case _ of
          Left err | String.contains (Pattern "6.0.2 not found in metadata for prelude") err -> pure unit
          _ -> Eff.fail "Expected an unknown dependency version to fail before installation."
        void $ API.publish env.dhallTypes (supplied "6.0.1")
        assertPublicationState effectName effectVersion { storage: true, metadata: true, manifest: true }

    Spec.it "keeps the recorded matrix plan when Pursuit lookup or upload fails on recovery" \env -> do
      Test.Eff.runPublishMock env do
        { matrix } <- API.publish env.dhallTypes effectPublishArgs
        attempted <- Eff.liftEffect $ Ref.new false
        let
          owners = Just $ NonEmptyArray.singleton $ API.getPacchettiBotti "new-owner"
          changeOwners (Metadata metadata) = Just $ Metadata metadata { owners = owners }
          unavailable = Pursuit.Pursuit
            { getPublishedVersions: \_ -> Eff.fail "Pursuit unavailable"
            , publish: \_ -> Eff.liftEffect $ Ref.write true attempted
            }
          rejected = Pursuit.Pursuit
            { getPublishedVersions: \_ -> pure Map.empty
            , publish: \_ -> Eff.liftEffect (Ref.write true attempted) *> Eff.fail "Upload failed"
            }
          check pursuit = do
            result <- Eff.local (const pursuit) $ API.resumePublish env.dhallTypes effectPublishArgs
            unless (isJust matrix && result.matrix == matrix) $ Eff.fail "Lost the original matrix plan"
            current <- Registry.readMetadata effectName
            unless ((current >>= un Metadata >>> _.owners) == owners) $ Eff.fail "Restored outdated owners"
        Eff.liftEffect $ Ref.modify_ (Map.update changeOwners effectName) env.metadata
        check unavailable
        whenM (Eff.liftEffect $ Ref.read attempted) $ Eff.fail "Uploaded without confirming docs were missing"
        check rejected
        unlessM (Eff.liftEffect $ Ref.read attempted) $ Eff.fail "Did not retry missing documentation"

    Spec.it "rechecks changed source under the same ref and version" \env -> do
      Test.Eff.runPublishMock env do
        void $ API.publish env.dhallTypes effectPublishArgs
        Iris.fromAff $ resetPublicationState env
        let path = Path.concat [ env.githubDir, "effect-4.0.0", "src", "Effect.purs" ]
        original <- Iris.fromAff $ FS.Aff.readTextFile UTF8 path
        Iris.fromAff $ FS.Aff.writeTextFile UTF8 path (original <> "\nbroken :: Int\nbroken = true\n")
        expectPublishFailure env.dhallTypes "compiler error"
        assertPublicationState effectName effectVersion { storage: false, metadata: false, manifest: false }

    Spec.it "Rejects fetched manifest identity mismatches before durable writes" \env -> do
      Test.Eff.runPublishMock env do
        let
          manifest name version ref owner = Array.fold
            [ "{\"name\":\"" <> name
            , "\",\"version\":\"" <> version
            , "\",\"license\":\"BSD-3-Clause\",\"location\":{\"githubOwner\":\"" <> owner
            , "\",\"githubRepo\":\"purescript-effect\"},\"ref\":\"" <> ref
            , "\",\"description\":\"Native side effects\",\"dependencies\":{\"prelude\":\">=6.0.0 <7.0.0\"}}"
            ]
          cases =
            [ { contents: manifest "effects" "4.0.0" "v4.0.0" "purescript", expected: "package name" }
            , { contents: manifest "effect" "4.0.1" "v4.0.0" "purescript", expected: "package version" }
            , { contents: manifest "effect" "4.0.0" "another-ref" "purescript", expected: "source ref" }
            , { contents: manifest "effect" "4.0.0" "v4.0.0" "another-owner", expected: "location" }
            ]
          manifestPath = Path.concat [ env.githubDir, "effect-4.0.0", "purs.json" ]

        for_ cases \testCase -> do
          Iris.fromAff $ FS.Aff.writeTextFile UTF8 manifestPath testCase.contents
          expectPublishFailure env.dhallTypes testCase.expected
          assertPublicationState effectName effectVersion { storage: false, metadata: false, manifest: false }

    Spec.describe "Publication retry reconciliation" do
      -- Storage, metadata, and the manifest index are the only durable writes in
      -- the publication pipeline. Failures before storage leave no state to
      -- reconcile; failures after the manifest happen after core publication is
      -- complete. These cases cover each partial durable state plus an upload
      -- whose write succeeds but whose response is ambiguous.
      Spec.it "Reconciles every partial durable publication state" \env -> do
        Test.Eff.runPublishMock env do
          Eff.liftEffect $ Ref.write
            [ Test.Eff.FailStorageUploadAfterWrite
            , Test.Eff.FailMetadataWrite
            , Test.Eff.FailManifestWrite
            ]
            env.failurePlan

          -- The upload becomes durable before reporting failure. Publication
          -- verifies it and continues until the planned metadata failure.
          expectPublishFailure env.dhallTypes "Injected metadata write failure"
          assertPublicationState effectName effectVersion { storage: true, metadata: false, manifest: false }

          -- The first retry reuses storage and repairs metadata, then encounters
          -- the planned manifest failure at the next durable boundary.
          expectPublishFailure env.dhallTypes "Injected manifest write failure"
          assertPublicationState effectName effectVersion { storage: true, metadata: true, manifest: false }

          let storedTarballPath = Path.concat [ env.storageDir, "effect-4.0.0.tar.gz" ]
          storedTarball <- Iris.fromAff $ FS.Aff.readFile storedTarballPath
          Iris.fromAff $ FS.Aff.writeTextFile UTF8 storedTarballPath "corrupted tarball"
          expectPublishFailure env.dhallTypes "Integrity check failed"
          assertPublicationState effectName effectVersion { storage: true, metadata: true, manifest: false }
          Iris.fromAff $ FS.Aff.writeFile storedTarballPath storedTarball

          let sourceDir = Path.concat [ env.githubDir, "effect-4.0.0" ]
          let bowerPath = Path.concat [ sourceDir, "bower.json" ]
          let licensePath = Path.concat [ sourceDir, "LICENSE" ]
          originalBower <- Iris.fromAff $ FS.Aff.readTextFile UTF8 bowerPath
          originalLicense <- Iris.fromAff $ FS.Aff.readTextFile UTF8 licensePath
          mitLicense <- Iris.fromAff $ FS.Aff.readTextFile UTF8 (Path.concat [ env.githubDir, "slug-3.0.0", "LICENSE" ])
          Iris.fromAff $ FS.Aff.writeTextFile UTF8 bowerPath $ String.replace (Pattern "BSD-3-Clause") (Replacement "MIT") originalBower
          Iris.fromAff $ FS.Aff.writeTextFile UTF8 licensePath mitLicense
          expectPublishFailure env.dhallTypes "source manifest differs from the manifest in the existing tarball"
          assertPublicationState effectName effectVersion { storage: true, metadata: true, manifest: false }

          Iris.fromAff $ FS.Aff.writeTextFile UTF8 bowerPath originalBower
          Iris.fromAff $ FS.Aff.writeTextFile UTF8 licensePath originalLicense
          API.publish env.dhallTypes effectPublishArgs >>= case _ of
            { matrix: Just _ } -> pure unit
            _ -> Eff.fail "Expected retrying the incomplete publication to report a newly completed publication."
          assertPublicationState effectName effectVersion { storage: true, metadata: true, manifest: true }
          Iris.fromAff $ resetPublicationState env

          -- Pre-existing, unverifiable storage must never be overwritten.
          Iris.fromAff $ FS.Aff.writeTextFile UTF8 storedTarballPath "conflicting tarball"
          expectPublishFailure env.dhallTypes "existing tarball in storage could not be verified"
          assertPublicationState effectName effectVersion { storage: true, metadata: false, manifest: false }
  where
  withCleanEnv :: (PipelineEnv -> Aff Unit) -> Aff Unit
  withCleanEnv action = Aff.bracket Tmp.mkTmpDir FS.Extra.remove \workdir -> do
    dhallTypes <- liftEffect $ Path.resolve [] "types"
    let
      copyFixture path = FS.Extra.copy { from: Path.concat [ "app", "fixtures", path ], to: Path.concat [ workdir, path ], preserveTimestamps: true }
      storageDir = Path.concat [ workdir, "registry-storage" ]
      githubDir = Path.concat [ workdir, "github-packages" ]
      metadataDir = Path.concat [ workdir, "registry", "metadata" ]
      indexDir = Path.concat [ workdir, "registry-index" ]
    traverse_ copyFixture [ "registry-index", "registry", "registry-storage", "github-packages" ]

    -- Integration fixtures already include effect. Publish it from scratch here.
    FS.Extra.remove $ Path.concat [ storageDir, "effect-4.0.0.tar.gz" ]
    FS.Extra.remove $ Path.concat [ metadataDir, "effect.json" ]
    FS.Extra.remove $ Path.concat [ indexDir, "ef" ]

    initialMetadata <- Test.Eff.runBaseEffects $ Registry.readAllMetadataFromDisk metadataDir
    initialIndex <- Test.Eff.runBaseEffects $ Registry.readManifestIndexFromDisk indexDir
    metadata <- liftEffect $ Ref.new initialMetadata
    index <- liftEffect $ Ref.new initialIndex
    failurePlan <- liftEffect $ Ref.new []
    action { workdir, dhallTypes, failurePlan, metadata, initialMetadata, index, initialIndex, storageDir, githubDir }

checkBuildPlanToResolutions :: Spec.Spec Unit
checkBuildPlanToResolutions = do
  Spec.it "buildPlanToResolutions produces expected resolutions file format" do
    Assert.shouldEqual generatedResolutions expectedResolutions
  where
  installedResolutions = "testDir"

  resolutions = Map.fromFoldable
    [ Tuple (Utils.unsafePackageName "prelude") (Utils.unsafeVersion "1.0.0")
    , Tuple (Utils.unsafePackageName "bifunctors") (Utils.unsafeVersion "2.0.0")
    , Tuple (Utils.unsafePackageName "ordered-collections") (Utils.unsafeVersion "3.0.0")
    ]

  generatedResolutions =
    API.formatPursuitResolutions
      { resolutions
      , installedResolutions
      }

  expectedResolutions = Map.fromFoldable do
    packageName /\ version <- (Map.toUnfoldable resolutions :: Array _)
    let
      bowerName = RawPackageName ("purescript-" <> PackageName.print packageName)
      path = Path.concat [ installedResolutions, PackageName.print packageName <> "-" <> Version.print version ]
    pure $ Tuple bowerName { path, version }

parseSourceManifestSpec :: Spec.Spec Unit
parseSourceManifestSpec = do
  Spec.it "Rejects deprecated SPDX identifiers in purs.json" do
    dhallTypes <- liftEffect $ Path.resolve [] "types"
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \packageDir -> do
      let
        manifestPath = Path.concat [ packageDir, "purs.json" ]
        args =
          { packageDir
          , name: Utils.unsafePackageName "registry-lib"
          , version: Utils.unsafeVersion "0.0.1"
          , ref: "v0.0.1"
          , location: GitHub { owner: "purescript", repo: "registry-dev", subdir: Nothing }
          }

      FS.Aff.writeTextFile UTF8 manifestPath
        """{"name":"registry-lib","version":"0.0.1","license":"AGPL-3.0","location":{"githubOwner":"purescript","githubRepo":"registry-dev"},"ref":"v0.0.1","dependencies":{"prelude":">=6.0.0 <7.0.0"}}"""

      result <- Test.Eff.runBaseEffects $ Eff.attempt $ API.parseSourceManifest dhallTypes args

      case result of
        Left err ->
          unless (String.contains (Pattern "license field is not canonical") err) do
            Assert.fail $ "Expected a canonical license error, but got: " <> err
        Right _ ->
          Assert.fail "Expected parseSourceManifest to reject deprecated SPDX identifiers"

removeIgnoredTarballFiles :: Spec.Spec Unit
removeIgnoredTarballFiles = Spec.before runBefore do
  Spec.it "Picks correct files when packaging a tarball" \{ tmp, writeDirectories, writeFiles } -> do
    let
      goodDirectories = [ "src" ]
      goodFiles = [ "purs.json", "README.md", "LICENSE", Path.concat [ "src", "Main.purs" ], Path.concat [ "src", "Main.js" ] ]

    writeDirectories (goodDirectories <> Constants.ignoredDirectories)
    writeFiles (goodFiles <> Constants.ignoredFiles)

    API.removeIgnoredTarballFiles tmp

    paths <- FastGlob.match tmp [ "**/*" ]

    let
      ignoredPaths = Constants.ignoredDirectories <> Constants.ignoredFiles
      acceptedPaths = goodDirectories <> goodFiles

    for_ ignoredPaths \path ->
      paths.succeeded `Assert.shouldNotContain` path

    for_ acceptedPaths \path -> do
      paths.succeeded `Assert.shouldContain` path
  where
  runBefore = do
    tmp <- Tmp.mkTmpDir

    let
      inTmp :: FilePath -> FilePath
      inTmp path = Path.concat [ tmp, path ]

      writeDirectories :: Array FilePath -> _
      writeDirectories = traverse_ (FS.Extra.ensureDirectory <<< inTmp)

      writeFiles :: Array FilePath -> _
      writeFiles = traverse_ (\path -> FS.Aff.writeTextFile UTF8 (inTmp path) "<test>")

    pure { tmp, writeDirectories, writeFiles }

copySourceFiles :: Spec.Spec Unit
copySourceFiles = Spec.before runBefore do
  let
    goodDirectories = [ "src" ]
    goodFiles = [ "purs.json", "README.md", "LICENSE", Path.concat [ "src", "Main.purs" ], Path.concat [ "src", "Main.js" ] ]

  Spec.it "Only copies always-included files by default" \{ source, destination, writeDirectories, writeFiles } -> do
    writeDirectories (goodDirectories <> Constants.ignoredDirectories <> [ "test" ])
    writeFiles (goodFiles <> Constants.ignoredFiles <> [ Path.concat [ "test", "Main.purs" ] ])

    Test.Eff.runBaseEffects $ API.copyPackageSourceFiles { includeFiles: Nothing, excludeFiles: Nothing, source, destination }

    paths <- FastGlob.match destination [ "**/*" ]

    let
      acceptedPaths = goodDirectories <> goodFiles
      ignoredPaths = Constants.ignoredDirectories <> Constants.ignoredFiles

    for_ acceptedPaths \path -> do
      paths.succeeded `Assert.shouldContain` path

    for_ ignoredPaths \path -> do
      paths.succeeded `Assert.shouldNotContain` path

  Spec.it "Copies user-specified files" \{ source, destination, writeDirectories, writeFiles } -> do
    let
      includeFiles = NonEmptyArray.fromArray =<< sequence [ NonEmptyString.fromString "test/**/*.purs" ]
      testDir = [ "test" ]
      testFiles = [ Path.concat [ "test", "Main.purs" ], Path.concat [ "test", "Test.purs" ] ]

    writeDirectories (goodDirectories <> testDir)
    writeFiles (goodFiles <> testFiles)

    Test.Eff.runBaseEffects $ API.copyPackageSourceFiles { includeFiles, excludeFiles: Nothing, source, destination }

    paths <- FastGlob.match destination [ "**/*" ]

    let acceptedPaths = goodDirectories <> goodFiles <> testDir <> testFiles

    for_ acceptedPaths \path -> do
      paths.succeeded `Assert.shouldContain` path

  Spec.it "Does not copy user-specified excluded files" \{ source, destination, writeDirectories, writeFiles } -> do
    let
      includeFiles = NonEmptyArray.fromArray =<< sequence [ NonEmptyString.fromString "test/**/*.purs" ]
      excludeFiles = NonEmptyArray.fromArray =<< sequence [ NonEmptyString.fromString "test/**/Test.purs" ]
      testDir = [ "test" ]
      testMain = Path.concat [ "test", "Main.purs" ]
      testTest = Path.concat [ "test", "Test.purs" ]
      testFiles = [ testMain, testTest ]

    writeDirectories (goodDirectories <> testDir)
    writeFiles (goodFiles <> testFiles)

    Test.Eff.runBaseEffects $ API.copyPackageSourceFiles { includeFiles, excludeFiles, source, destination }

    paths <- FastGlob.match destination [ "**/*" ]

    let acceptedPaths = goodDirectories <> goodFiles <> testDir <> [ testMain ]

    for_ acceptedPaths \path -> do
      paths.succeeded `Assert.shouldContain` path

  Spec.it "Won't exclude always included files" \{ source, destination, writeDirectories, writeFiles } -> do
    let
      includeFiles = NonEmptyArray.fromArray =<< sequence [ NonEmptyString.fromString "test/**/*.purs" ]
      excludeFiles = Just $ NonEmptyArray.singleton (NonEmptyString.nes (Proxy :: _ "purs.json"))

    writeDirectories (goodDirectories)
    writeFiles (goodFiles)

    Test.Eff.runBaseEffects $ API.copyPackageSourceFiles { includeFiles, excludeFiles, source, destination }

    paths <- FastGlob.match destination [ "**/*" ]

    let acceptedPaths = goodDirectories <> goodFiles

    for_ acceptedPaths \path -> do
      paths.succeeded `Assert.shouldContain` path

  where
  runBefore = do
    tmp <- Tmp.mkTmpDir
    destTmp <- Tmp.mkTmpDir

    let
      inTmp :: FilePath -> FilePath
      inTmp path = Path.concat [ tmp, path ]

      writeDirectories :: Array FilePath -> _
      writeDirectories = traverse_ (FS.Extra.ensureDirectory <<< inTmp)

      writeFiles :: Array FilePath -> _
      writeFiles = traverse_ (\path -> FS.Aff.writeTextFile UTF8 (inTmp path) "module Module where")

    pure { source: tmp, destination: destTmp, writeDirectories, writeFiles }

licenseValidation :: Spec.Spec Unit
licenseValidation = do
  let
    fixtures = Path.concat [ "app", "fixtures", "licenses", "halogen-hooks" ]
    deprecatedFixture = Path.concat [ "app", "fixtures", "licenses", "deprecated-agpl" ]
    ambiguousFixture = Path.concat [ "app", "fixtures", "licenses", "ambiguous-gfdl" ]

  Spec.describe "validateLicense" do
    Spec.it "Passes when manifest license covers all detected licenses" do
      -- The halogen-hooks fixture has MIT in LICENSE and Apache-2.0 in package.json
      let manifestLicense = unsafeLicense "MIT AND Apache-2.0"
      result <- Test.Eff.runBaseEffects $ validateLicense fixtures manifestLicense
      Assert.shouldEqual Nothing result

    Spec.it "Fails when manifest license does not cover a detected license" do
      -- Manifest says MIT only, but Apache-2.0 is also in package.json
      let manifestLicense = unsafeLicense "MIT"
      result <- Test.Eff.runBaseEffects $ validateLicense fixtures manifestLicense
      case result of
        Just (LicenseMismatch { detected }) ->
          -- Should detect that Apache-2.0 is not covered
          Assert.shouldContain (map License.print detected) "Apache-2.0"
        _ ->
          Assert.fail "Expected LicenseMismatch error"

    Spec.it "Fails when manifest has completely different license" do
      -- Manifest says BSD-3-Clause, but fixture has MIT and Apache-2.0
      let manifestLicense = unsafeLicense "BSD-3-Clause"
      result <- Test.Eff.runBaseEffects $ validateLicense fixtures manifestLicense
      case result of
        Just (LicenseMismatch { manifest: ml, detected }) -> do
          Assert.shouldEqual "BSD-3-Clause" (License.print ml)
          -- Both MIT and Apache-2.0 should be in the detected licenses
          Assert.shouldContain (map License.print detected) "MIT"
          Assert.shouldContain (map License.print detected) "Apache-2.0"
        _ ->
          Assert.fail "Expected LicenseMismatch error"

    Spec.it "Passes when manifest uses OR conjunction" do
      -- OR conjunction is also valid - means either license applies
      let manifestLicense = unsafeLicense "MIT OR Apache-2.0"
      result <- Test.Eff.runBaseEffects $ validateLicense fixtures manifestLicense
      Assert.shouldEqual Nothing result

    Spec.it "Canonicalizes deterministic deprecated detected licenses during validation" do
      let manifestLicense = unsafeLicense "MIT"
      result <- Test.Eff.runBaseEffects $ validateLicense deprecatedFixture manifestLicense
      case result of
        Just (LicenseMismatch { detected }) ->
          Assert.shouldContain (map License.print detected) "AGPL-3.0-only"
        _ ->
          Assert.fail "Expected LicenseMismatch error"

    Spec.it "Preserves ambiguous deprecated detected licenses during validation" do
      let manifestLicense = unsafeLicense "MIT"
      result <- Test.Eff.runBaseEffects $ validateLicense ambiguousFixture manifestLicense
      case result of
        Just (LicenseMismatch { detected }) ->
          Assert.shouldContain (map License.print detected) "GFDL-1.3"
        _ ->
          Assert.fail "Expected LicenseMismatch error"

unsafeLicense :: String -> License
unsafeLicense str = unsafeFromRight $ License.parse str
