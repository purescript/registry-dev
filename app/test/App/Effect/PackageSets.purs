module Test.Registry.App.Effect.PackageSets (spec) where

import Registry.App.Prelude

import Data.Map as Map
import Data.Set as Set
import Effect.Aff as Aff
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment ((&))
import Iris.Effect.Environment as Environment
import Node.FS.Aff as FS.Aff
import Node.FS.Sync as FS.Sync
import Node.Path as Path
import Registry.App.CLI.Tar as Tar
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.PackageSets (Change(..))
import Registry.App.Effect.PackageSets as PackageSets
import Registry.App.Effect.Registry (RegistryRead(..))
import Registry.App.Effect.Storage as Storage
import Registry.App.Iris.Aff as Iris
import Registry.App.ManifestSnapshot as ManifestSnapshot
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Tmp as Tmp
import Registry.ManifestIndex as ManifestIndex
import Registry.PackageName as PackageName
import Registry.Test.Assert as Assert
import Registry.Test.Assert.Eff as Test.Eff
import Registry.Test.Utils as Utils
import Registry.Version as Version
import Test.Spec as Spec

spec :: Spec.Spec Unit
spec = do
  Spec.describe "package set recovery" do
    for_ [ true, false ] \hasBackup ->
      Spec.it (if hasBackup then "Discards output after an interrupted upgrade" else "Retains output when no backup remains") do
        Aff.bracket Tmp.mkTmpDir FS.Extra.remove \tmp -> do
          let
            output = Path.concat [ tmp, "output" ]
            backup = Path.concat [ tmp, "output-backup" ]
            oldSet = (un PackageSet packageSet) { packages = Map.singleton (Utils.unsafePackageName "missing") (Utils.unsafeVersion "1.0.0") }
          FS.Extra.ensureDirectory output
          when hasBackup $ FS.Extra.ensureDirectory backup
          -- Stop at installation, after recovery but before invoking a compiler.
          let
            RegistryRead ops = Test.Eff.emptyRegistryRead
            registry = RegistryRead ops { readMetadata = \_ -> pure Nothing }
            services = registry & Storage.downloads Test.Eff.emptyStorage & (mempty :: Log)
          result <- Iris.toAff do
            packageSets <- Eff.provide services (PackageSets.live tmp)
            Eff.provide (Environment.singleton packageSets) $ PackageSets.upgradeAtomic (PackageSet oldSet) oldSet.compiler Map.empty
          result `Assert.shouldEqual` Left "No metadata found for missing@1.0.0"
          liftEffect (FS.Sync.exists output) >>= (_ `Assert.shouldEqual` not hasBackup)
          liftEffect (FS.Sync.exists backup) >>= (_ `Assert.shouldEqual` false)

    Spec.it "Rolls back a broken update before trying the next change" $ Aff.bracket Tmp.mkTmpDir FS.Extra.remove \tmp -> do
      let
        equality = Utils.unsafePackageName "type-equality"
        coerce = Utils.unsafePackageName "unsafe-coerce"
        previous = Utils.unsafeVersion "4.0.1"
        broken = Utils.unsafeVersion "4.0.2"
        removable = Utils.unsafeVersion "6.0.0"
        oldSet = (un PackageSet packageSet) { packages = Map.fromFoldable [ Tuple equality previous, Tuple coerce removable ] }
        failed = Map.singleton equality (Update broken)
        succeeded = Map.singleton coerce Remove
        index = unsafeFromRight $ ManifestIndex.fromSet ManifestIndex.IgnoreRanges $ Set.fromFoldable
          [ mkManifest equality previous [], mkManifest equality broken [], mkManifest coerce removable [] ]
        metadata = Map.fromFoldable
          [ Utils.unsafeMetadata "type-equality" [ Tuple "4.0.1" [ "0.15.2" ], Tuple "4.0.2" [ "0.15.2" ] ]
          , Utils.unsafeMetadata "unsafe-coerce" [ Tuple "6.0.0" [ "0.15.2" ] ]
          ]
        RegistryRead ops = Test.Eff.emptyRegistryRead
        registry = RegistryRead ops { readManifestSnapshot = Eff.liftEffect (ManifestSnapshot.fromIndex index), readMetadata = \name -> pure $ Map.lookup name metadata }
        dirtyOutput = Path.concat [ tmp, "output", "partial-build" ]
        download = Storage.Download \_ version path _ -> do
          let source = if version == broken then tmp else Path.concat [ "app", "fixtures", "registry-storage" ]
          when (version == broken) $ Iris.fromAff $ FS.Aff.writeTextFile UTF8 dirtyOutput "incomplete"
          Iris.fromAff $ FS.Aff.copyFile (Path.concat [ source, Path.basename path ]) path
      FS.Extra.ensureDirectory (Path.concat [ tmp, "type-equality-4.0.2", "src" ])
      FS.Aff.writeTextFile UTF8 (Path.concat [ tmp, "type-equality-4.0.2", "src", "Broken.purs" ]) "module Broken where\nbroken = missing\n"
      Test.Eff.runBaseEffects $ Tar.create { cwd: tmp, folderName: "type-equality-4.0.2" }
      result <- Iris.toAff do
        service <- Eff.provide (registry & download & (mempty :: Log)) $ PackageSets.live tmp
        Eff.provide (Environment.singleton service) $ PackageSets.upgradeSequential (PackageSet oldSet) oldSet.compiler (Map.union failed succeeded)
      case result of
        Right (Just upgrade) -> do
          upgrade.failed `Assert.shouldEqual` failed
          upgrade.succeeded `Assert.shouldEqual` succeeded
          (un PackageSet upgrade.result).packages `Assert.shouldEqual` Map.singleton equality previous
          (un PackageSet upgrade.result).version `Assert.shouldEqual` Version.bumpMajor oldSet.version
        Left err -> Assert.fail err
        Right Nothing -> Assert.fail "Expected the independent removal to succeed."
      FS.Aff.readdir (Path.concat [ tmp, "packages" ]) >>= (_ `Assert.shouldEqual` [ "type-equality@4.0.1" ])
      liftEffect (FS.Sync.exists dirtyOutput) >>= (_ `Assert.shouldEqual` false)
      liftEffect (FS.Sync.exists (Path.concat [ tmp, "output-backup" ])) >>= (_ `Assert.shouldEqual` false)

  Spec.it "Falls back to sequential upgrades only for a rejected atomic batch" do
    let
      changes = Map.singleton (fst assert) Remove
      run atomic = do
        let
          service = PackageSets.PackageSets
            { upgradeAtomic: \_ _ _ -> atomic
            , upgradeSequential: \_ _ _ -> pure Nothing
            }
        Iris.toAff $ Eff.provide (Environment.singleton service) $
          PackageSets.upgradeSequential packageSet (un PackageSet packageSet).compiler changes
    accepted <- run (pure (Right packageSet))
    accepted `Assert.shouldEqual` Right (Just { failed: Map.empty, succeeded: changes, result: packageSet })
    rejected <- run (pure (Left "compilation failed"))
    rejected `Assert.shouldEqual` Right Nothing
    failed <- run (Eff.fail "missing compiler")
    failed `Assert.shouldEqual` Left "missing compiler"

  Spec.describe "validatePackageSetCandidates" do
    let
      a = Utils.unsafePackageName "a"
      b = Utils.unsafePackageName "b"
      c = Utils.unsafePackageName "c"
      d = Utils.unsafePackageName "d"
      v1 = Utils.unsafeVersion "1.0.0"
      v2 = Utils.unsafeVersion "2.0.0"
      index = unsafeFromRight $ ManifestIndex.fromSet ManifestIndex.IgnoreRanges $ Set.fromFoldable
        [ mkManifest a v1 [ b ]
        , mkManifest a v2 []
        , mkManifest b v1 [ c ]
        , mkManifest c v1 []
        , mkManifest c v2 [ d ]
        , mkManifest d v1 []
        ]
      validate packages = PackageSets.validatePackageSetCandidates index (PackageSet (un PackageSet packageSet) { packages = packages })
      chain = Map.fromFoldable [ Tuple a v1, Tuple b v1, Tuple c v1 ]

    Spec.it "Rejects additions that sort before their missing dependency, keeping unrelated candidates" do
      let result = validate Map.empty (map Just (Map.insert d v1 (Map.insert c (Version.bumpPatch v1) chain)))
      result.accepted `Assert.shouldEqual` Map.singleton d (Just v1)
      result.rejected `Assert.shouldEqual` Map.fromFoldable
        [ Tuple a { value: Just v1, reason: "Missing dependencies (b)" }
        , Tuple b { value: Just v1, reason: "Missing dependencies (c)" }
        , Tuple c { value: Just (Version.bumpPatch v1), reason: "No manifest entry exists in the registry index." }
        ]

    Spec.it "Keeps an existing dependency available when its proposed upgrade is rejected" do
      let
        packages = Map.fromFoldable [ Tuple c v1, Tuple d v1 ]
        changes = Map.insert d Nothing (map Just (Map.insert c v2 chain))
        result = validate packages changes
      result.accepted `Assert.shouldEqual` Map.delete c changes
      result.rejected `Assert.shouldEqual` Map.singleton c { value: Just v2, reason: "Missing dependencies (d)" }

    Spec.it "A blocked removal also blocks removing its dependencies" do
      let result = validate chain (Map.fromFoldable [ Tuple b Nothing, Tuple c Nothing ])
      result.accepted `Assert.shouldEqual` Map.empty
      result.rejected `Assert.shouldEqual` Map.fromFoldable
        [ Tuple b { value: Nothing, reason: "Has dependents that aren't also being removed (a@1.0.0)" }
        , Tuple c { value: Nothing, reason: "Has dependents that aren't also being removed (b@1.0.0)" }
        ]

    Spec.it "Allows a chain of removals when an accepted update drops the dependency" do
      let changes = Map.fromFoldable [ Tuple a (Just v2), Tuple b Nothing, Tuple c Nothing ]
      validate chain changes `Assert.shouldEqual` { accepted: changes, rejected: Map.empty }

  Spec.it "Reports package set changelog correctly" do
    let
      operations = Map.fromFoldable
        [ map (const Remove) assert
        , map (Version.bumpPatch >>> Update) effect
        , Tuple (Utils.unsafePackageName "math") (Update (Utils.unsafeVersion "1.0.0"))
        ]

    PackageSets.commitMessage packageSet operations (Utils.unsafeVersion "2.0.0") `Assert.shouldEqual` packageSetCommitMessage

  Spec.it "Reports package set changelog correctly (no updates)" do
    let
      operations = Map.fromFoldable
        [ map (const Remove) assert
        , Tuple (Utils.unsafePackageName "math") (Update (Utils.unsafeVersion "1.0.0"))
        ]

    PackageSets.commitMessage packageSet operations (Utils.unsafeVersion "2.0.0") `Assert.shouldEqual` packageSetCommitMessageNoUpdates

  Spec.describe "orderChanges" do
    Spec.it "Orders removals in reverse topological order (dependents before dependencies)" do
      -- Given: foo depends on bar (bar is a dependency of foo)
      -- When: both are being removed
      -- Then: foo (dependent) should be removed before bar (dependency)
      let
        foo = Utils.unsafePackageName "foo"
        bar = Utils.unsafePackageName "bar"
        v1 = Utils.unsafeVersion "1.0.0"

        index = unsafeFromRight $ ManifestIndex.fromSet ManifestIndex.IgnoreRanges $ Set.fromFoldable
          [ mkManifest bar v1 []
          , mkManifest foo v1 [ bar ]
          ]

        packages = Map.fromFoldable
          [ Tuple bar v1
          , Tuple foo v1
          ]

        changes = Map.fromFoldable
          [ Tuple bar Remove
          , Tuple foo Remove
          ]

        result = PackageSets.orderChanges index packages changes
        names = map fst result

      -- foo (dependent) must come before bar (dependency)
      names `Assert.shouldEqual` [ foo, bar ]

    Spec.it "Orders updates in topological order (dependencies before dependents)" do
      -- Given: foo depends on bar (bar is a dependency of foo)
      -- When: both are being updated
      -- Then: bar (dependency) should be updated before foo (dependent)
      let
        foo = Utils.unsafePackageName "foo"
        bar = Utils.unsafePackageName "bar"
        v2 = Utils.unsafeVersion "2.0.0"

        index = unsafeFromRight $ ManifestIndex.fromSet ManifestIndex.IgnoreRanges $ Set.fromFoldable
          [ mkManifest bar v2 []
          , mkManifest foo v2 [ bar ]
          ]

        packages = Map.fromFoldable
          [ Tuple bar (Utils.unsafeVersion "1.0.0")
          , Tuple foo (Utils.unsafeVersion "1.0.0")
          ]

        changes = Map.fromFoldable
          [ Tuple bar (Update v2)
          , Tuple foo (Update v2)
          ]

        result = PackageSets.orderChanges index packages changes
        names = map fst result

      -- bar (dependency) must come before foo (dependent)
      names `Assert.shouldEqual` [ bar, foo ]

  Spec.describe "extraneousPackageDirs" do
    Spec.it "Returns empty when packages/ matches the target set" do
      let
        target = Map.fromFoldable
          [ Tuple (Utils.unsafePackageName "aff") (Utils.unsafeVersion "7.0.0")
          , Tuple (Utils.unsafePackageName "prelude") (Utils.unsafeVersion "6.0.0")
          ]
        existing = [ "aff@7.0.0", "prelude@6.0.0" ]
      PackageSets.extraneousPackageDirs target existing `Assert.shouldEqual` []

    Spec.it "Identifies stale packages not in the target set" do
      let
        target = Map.fromFoldable
          [ Tuple (Utils.unsafePackageName "aff") (Utils.unsafeVersion "7.0.0")
          ]
        existing = [ "aff@7.0.0", "stale@1.0.0", "old-pkg@2.0.0" ]
      PackageSets.extraneousPackageDirs target existing `Assert.shouldEqual` [ "stale@1.0.0", "old-pkg@2.0.0" ]

    Spec.it "Identifies old versions of updated packages as extraneous" do
      let
        target = Map.fromFoldable
          [ Tuple (Utils.unsafePackageName "aff") (Utils.unsafeVersion "8.0.0")
          ]
        existing = [ "aff@7.0.0" ]
      PackageSets.extraneousPackageDirs target existing `Assert.shouldEqual` [ "aff@7.0.0" ]

    Spec.it "Returns all dirs when target set is empty" do
      let
        target = Map.empty :: Map PackageName Version
        existing = [ "aff@7.0.0", "prelude@6.0.0" ]
      PackageSets.extraneousPackageDirs target existing `Assert.shouldEqual` [ "aff@7.0.0", "prelude@6.0.0" ]

    Spec.it "Returns empty when packages/ is empty" do
      let
        target = Map.fromFoldable
          [ Tuple (Utils.unsafePackageName "aff") (Utils.unsafeVersion "7.0.0")
          ]
      PackageSets.extraneousPackageDirs target [] `Assert.shouldEqual` []

    Spec.it "Processes updates before removals" do
      let
        foo = Utils.unsafePackageName "foo"
        bar = Utils.unsafePackageName "bar"
        v1 = Utils.unsafeVersion "1.0.0"
        v2 = Utils.unsafeVersion "2.0.0"

        index = unsafeFromRight $ ManifestIndex.fromSet ManifestIndex.IgnoreRanges $ Set.fromFoldable
          [ mkManifest bar v1 []
          , mkManifest foo v2 []
          ]

        packages = Map.fromFoldable
          [ Tuple bar v1
          , Tuple foo (Utils.unsafeVersion "1.0.0")
          ]

        changes = Map.fromFoldable
          [ Tuple bar Remove
          , Tuple foo (Update v2)
          ]

        result = PackageSets.orderChanges index packages changes
        names = map fst result

      -- Updates come before removals
      names `Assert.shouldEqual` [ foo, bar ]

packageSet :: PackageSet
packageSet = PackageSet
  { compiler: Utils.unsafeVersion "0.15.2"
  , published: Utils.unsafeDate "2022-07-25"
  , version: Utils.unsafeVersion "4.2.0"
  , packages: Map.fromFoldable do
      [ assert
      , console
      , effect
      , prelude
      ]
  }

assert :: Tuple PackageName Version
assert = Tuple (Utils.unsafePackageName "assert") (Utils.unsafeVersion "6.0.0")

console :: Tuple PackageName Version
console = Tuple (Utils.unsafePackageName "console") (Utils.unsafeVersion "6.0.0")

effect :: Tuple PackageName Version
effect = Tuple (Utils.unsafePackageName "effect") (Utils.unsafeVersion "4.0.0")

prelude :: Tuple PackageName Version
prelude = Tuple (Utils.unsafePackageName "prelude") (Utils.unsafeVersion "6.0.0")

packageSetCommitMessage :: String
packageSetCommitMessage =
  """Release 2.0.0 package set.

New packages:
  - math@1.0.0

Updated packages:
  - effect@4.0.0 -> 4.0.1

Removed packages:
  - assert@6.0.0
"""

packageSetCommitMessageNoUpdates :: String
packageSetCommitMessageNoUpdates =
  """Release 2.0.0 package set.

New packages:
  - math@1.0.0

Removed packages:
  - assert@6.0.0
"""

mkManifest :: PackageName -> Version -> Array PackageName -> Manifest
mkManifest name version deps = do
  let toRange v = ">=" <> Version.print v <> " <" <> Version.print (Version.bumpHighest v)
  Utils.unsafeManifest
    (PackageName.print name)
    (Version.print version)
    (map (\dep -> Tuple (PackageName.print dep) (toRange (Utils.unsafeVersion "1.0.0"))) deps)
