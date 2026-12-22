module Test.Registry.Scripts (main) where

import Registry.App.Prelude

import Data.Array as Array
import Data.Map as Map
import Dodo as Dodo
import Effect.Ref as Ref
import Iris.Effect.Assembly as Assembly
import Iris.Effect.Eff as Eff
import Registry.App.Effect.Log (Log(..))
import Registry.App.Effect.Registry (RegistryRead(..))
import Registry.App.Iris.Aff as Iris
import Registry.App.ManifestSnapshot as ManifestSnapshot
import Registry.ManifestIndex as ManifestIndex
import Registry.Scripts.PackageSetUpdater as Updater
import Registry.Test.Utils as Utils
import Test.Spec as Spec
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] $ Spec.describe "PackageSetUpdater dry run" do
  let
    atCutoff = "2024-01-02T00:00:00.000Z"
    packageSet = PackageSet
      { version: Utils.unsafeVersion "1.0.0"
      , compiler: Utils.unsafeVersion "0.15.10"
      , published: Utils.unsafeDate "2024-01-01"
      , packages: Map.singleton (Utils.unsafePackageName "unchanged") (Utils.unsafeVersion "1.0.0")
      }
    release version = Tuple version [ "0.15.10" ]
    reads =
      { readLatestPackageSet: pure (Just packageSet)
      , readMetadata: \_ -> Eff.fail "unexpected single metadata read"
      , readManifest: \_ _ -> Eff.fail "unexpected single manifest read"
      , readAllMetadata: pure $ Map.fromFoldable
          [ Utils.unsafeMetadata "candidate" [ release "2.0.0", release "1.0.0" ]
          , Utils.unsafeMetadata "unchanged" [ release "1.0.0" ]
          , Utils.unsafeMetadata "missing" [ release "1.0.0" ]
          ]
      , readManifestSnapshot: Eff.liftEffect $ ManifestSnapshot.fromIndex $ unsafeFromRight $ ManifestIndex.insert ManifestIndex.IgnoreRanges
          (Utils.unsafeManifest "candidate" "2.0.0" [])
          ManifestIndex.empty
      }

  Spec.it "includes the highest version at exactly 24 hours and reports rejected candidates" do
    { result, messages } <- dryRun atCutoff (RegistryRead reads)
    result `shouldEqual` Right unit
    Array.drop 1 messages `shouldEqual`
      [ "Found 2 candidates to validate"
      , "Some packages are not eligible for the package set:\nCannot be added or updated:\n  - missing@1.0.0: No manifest entry exists in the registry index."
      , "Validated 1 packages for package set update"
      , "[DRY RUN] Would submit package set update with packages:"
      , "  - candidate@2.0.0"
      ]

  Spec.it "skips the manifest index when all uploads are older than 24 hours" do
    { result, messages } <- dryRun "2024-01-02T00:00:00.001Z" $ RegistryRead reads
      { readManifestSnapshot = Eff.fail "unexpected index read" }
    result `shouldEqual` Right unit
    Array.last messages `shouldEqual` Just "No new packages for package set update."

  Spec.it "skips metadata when there is no package set" do
    { result, messages } <- dryRun atCutoff $ RegistryRead reads
      { readLatestPackageSet = pure Nothing, readAllMetadata = Eff.fail "unexpected metadata read" }
    result `shouldEqual` Right unit
    Array.last messages `shouldEqual` Just "No package set found, skipping package set updates"

  Spec.it "propagates registry errors instead of treating them as missing data" do
    { result } <- dryRun atCutoff $ RegistryRead reads { readLatestPackageSet = Eff.fail "checkout failed" }
    result `shouldEqual` Left "checkout failed"

dryRun :: String -> RegistryRead -> Aff { result :: Either String Unit, messages :: Array String }
dryRun now registry = do
  logs <- liftEffect $ Ref.new []
  let
    logger = Log \_ doc -> Eff.liftEffect $ Ref.modify_ (flip Array.snoc (Dodo.print Dodo.plainText Dodo.twoSpaces doc)) logs
    services = Assembly.closed Assembly.do
      Assembly.provide logger
      Assembly.provide registry
  result <- Iris.toAff $ Assembly.run services (Updater.update (pure (Utils.unsafeDateTime now)) Updater.DryRun "https://example.invalid")
  messages <- liftEffect $ Ref.read logs
  pure { result, messages }
