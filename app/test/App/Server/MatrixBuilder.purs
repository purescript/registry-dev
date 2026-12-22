module Test.Registry.App.Server.MatrixBuilder (spec) where

import Registry.App.Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Set as Set
import Effect.Aff as Aff
import Effect.Ref as Ref
import Iris.Effect.Deferred as Deferred
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment ((&))
import Iris.Effect.Environment as Environment
import Iris.Effect.Time as Time
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.API.V1 (Job(..), SortOrder(..))
import Registry.API.V1 as V1
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Registry (RegistryRead(..))
import Registry.App.Effect.Storage (Download(..))
import Registry.App.Iris.Aff as Iris
import Registry.App.ManifestSnapshot as ManifestSnapshot
import Registry.App.SQLite as SQLite
import Registry.App.Server.MatrixBuilder as MatrixBuilder
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Tmp as Tmp
import Registry.ManifestIndex as ManifestIndex
import Registry.PackageName as PackageName
import Registry.Solver as Solver
import Registry.Test.Assert.Eff (emptyRegistryRead, runBaseEffects)
import Registry.Test.Fixtures as Fixtures
import Registry.Test.Utils as Utils
import Test.Registry.App.SQLite (withDatabaseAff)
import Test.Spec as Spec
import Test.Spec.Assertions as Assert

spec :: Spec.Spec Unit
spec = do
  Spec.describe "installBuildPlan" do
    let
      packages =
        [ Tuple "console" "6.1.0"
        , Tuple "effect" "4.0.0"
        , Tuple "prelude" "6.0.1"
        , Tuple "slug" "3.0.0"
        , Tuple "unsafe-coerce" "6.0.0"
        ]
      plan = Map.fromFoldable $ packages <#> \(Tuple name version) ->
        Tuple (Utils.unsafePackageName name) { version: Utils.unsafeVersion version, hash: Fixtures.defaultHash, bytes: 1.0 }
      install download dir = do
        Eff.provide (Download download & (mempty :: Log)) $ MatrixBuilder.installBuildPlan plan dir

    Spec.it "unpacks the whole plan and removes every archive before returning" $ Aff.bracket Tmp.mkTmpDir FS.Extra.remove \dir -> do
      let
        download _ _ path _ = Iris.fromAff $ FS.Aff.copyFile (Path.concat [ "app", "fixtures", "registry-storage", Path.basename path ]) path
      result <- Iris.toAff $ install download dir
      result `Assert.shouldEqual` Right unit
      files <- Array.sort <$> FS.Aff.readdir dir
      files `Assert.shouldEqual` (packages <#> \(Tuple name version) -> name <> "-" <> version)

    Spec.it "stops claiming work immediately on a synchronous failure" $ Aff.bracket Tmp.mkTmpDir FS.Extra.remove \dir -> do
      started <- liftEffect $ Ref.new 0
      let download _ _ _ _ = Eff.liftEffect (Ref.modify_ (_ + 1) started) *> Eff.fail "download failed"
      result <- Iris.toAff $ install download dir
      result `Assert.shouldEqual` Left "download failed"
      liftEffect (Ref.read started) >>= Assert.shouldEqual 1

    Spec.it "runs four installs at once, cancels and joins siblings on failure, and skips queued work" $ Aff.bracket Tmp.mkTmpDir FS.Extra.remove \dir -> do
      started <- liftEffect $ Ref.new 0
      released <- liftEffect $ Ref.new 0
      result <- Iris.toAff $ Time.timeout 2_000 do
        ready <- Deferred.new
        blocked <- Deferred.new
        let
          cleanup = Time.sleep 0 *> Eff.liftEffect (Ref.modify_ (_ + 1) released)
          download _ _ _ _ = do
            n <- Eff.liftEffect $ Ref.modify (_ + 1) started
            if n == 1 then Deferred.await ready *> Eff.fail "download failed"
            else Eff.finally cleanup do
              when (n == 4) $ void $ Deferred.complete ready unit
              Deferred.await blocked
        install download dir
      result `Assert.shouldEqual` Left "download failed"
      liftEffect (Ref.read started) >>= Assert.shouldEqual 4
      liftEffect (Ref.read released) >>= Assert.shouldEqual 3

  Spec.it "a failed snapshot read interrupts its sibling and waits for cleanup" do
    released <- liftEffect $ Ref.new false
    result <- Iris.toAff $ Time.timeout 2_000 do
      started <- Deferred.new
      let
        RegistryRead reads = emptyRegistryRead
        cleanup = Time.sleep 10 *> Eff.liftEffect (Ref.write true released)
        reader = RegistryRead reads
          { readAllMetadata = Eff.finally cleanup do
              void $ Deferred.complete started unit
              Time.sleep 60_000 $> Map.empty
          , readManifestSnapshot = Deferred.await started *> Eff.fail "invalid index"
          }
      Eff.provide (Environment.singleton reader) (Eff.mapError MatrixBuilder.printSnapshotError $ void MatrixBuilder.readMatrixSnapshot)
    result `Assert.shouldEqual` Left "invalid index"
    liftEffect (Ref.read released) >>= Assert.shouldEqual true

  Spec.it "rejects an inconsistent snapshot through the typed failure channel" do
    { solverData, metadata } <- liftEffect $ setup [ "0.15.10" ]
    let
      RegistryRead reads = emptyRegistryRead
      reader = RegistryRead reads
        { readAllMetadata = pure (Map.delete preludeName metadata)
        , readManifestSnapshot = pure solverData.snapshot.manifests
        }
    result <- Iris.toAff $ Eff.provide (Environment.singleton reader) MatrixBuilder.readMatrixSnapshot
    case result of
      Left (MatrixBuilder.MissingMetadata name) -> PackageName.print name `Assert.shouldEqual` "prelude"
      _ -> Assert.fail "Expected MissingMetadata for prelude"

  Spec.it "matches a fresh solver index after metadata changes and compiler upgrades" do
    { solverData, index, metadata } <- liftEffect $ setup [ "0.15.10" ]
    let
      manifests = solverData.snapshot.manifests
      changed = Map.update (Just <<< addCompiler (Utils.unsafeVersion "4.0.0") compiler_0_15_11) effectName metadata
      removed = Map.update (\(Metadata m) -> Just $ Metadata m { published = Map.empty }) preludeName changed
      check versions current = do
        actual <- liftEffect $ ManifestSnapshot.compilerIndex manifests versions current
        unless (actual == Right (Solver.buildCompilerIndex versions index current)) do
          Assert.fail "Incremental compiler index disagreed with a full rebuild."
    check allCompilers metadata
    check allCompilers changed
    check allCompilers removed
    check allCompilers metadata
    check (NonEmptyArray.cons (Utils.unsafeVersion "0.15.9") allCompilers) metadata

  Spec.describe "solveDependantsForCompiler" do
    Spec.it "cascades to dependant for a new compiler" do
      { solverData } <- liftEffect $ setup [ "0.15.10" ]
      result <- runSolver solverData
      let names = Set.map _.name result
      unless (Set.member effectName names) do
        Assert.fail $ "Expected cascade to effect, but got: "
          <> show (Set.map PackageName.print names)

    Spec.it "skips dependant already tested with this compiler" do
      { solverData } <- liftEffect $ setup [ "0.15.10", "0.15.11" ]
      result <- runSolver solverData
      unless (Set.isEmpty result) do
        Assert.fail "Expected empty result set when compiler already tested"

    Spec.it "propagates through already-compiled packages to reach stranded dependants" do
      -- This is a regression test for a specific scenario when cascading matrix
      -- jobs for a new compiler. Setup:
      --
      --   prelude@5.0.0  (no deps)
      --   prelude@6.0.0  (no deps)
      --   leaf-dep@4.0.0 (prelude >=4.0.0 <6.0.0)  -- old, wants old prelude
      --   leaf-dep@6.0.0 (prelude >=6.0.0 <7.0.0)  -- new, wants new prelude
      --   mid-pkg@1.0.0  (leaf-dep >=4.0.0 <7.0.0) -- wide range on leaf-dep
      --   top-pkg@1.0.0  (mid-pkg >=1.0.0 <2.0.0, prelude >=6.0.0 <7.0.0)
      --
      -- top-pkg's prelude constraint forces the solver to pick leaf-dep@6.0.0.
      -- When the old dep path completes first (leaf-dep@4.0.0 -> mid-pkg),
      -- top-pkg fails because leaf-dep@6.0.0 isn't ready. Later when
      -- leaf-dep@6.0.0 completes, mid-pkg already has the compiler. Without
      -- special care (solveDependantsForCompiler recursing into transitive
      -- dependants), the cascade stops at mid-pkg and top-pkg is never
      -- retriggered.
      let
        cascadeIndex = Utils.fromRight "Failed to build ManifestIndex" do
          ManifestIndex.insert ManifestIndex.ConsiderRanges prelude5Manifest ManifestIndex.empty
            >>= ManifestIndex.insert ManifestIndex.ConsiderRanges preludeManifest
            >>= ManifestIndex.insert ManifestIndex.ConsiderRanges leafDep4Manifest
            >>= ManifestIndex.insert ManifestIndex.ConsiderRanges leafDep6Manifest
            >>= ManifestIndex.insert ManifestIndex.ConsiderRanges midPkgManifest
            >>= ManifestIndex.insert ManifestIndex.ConsiderRanges topPkgManifest

        -- Initial state: all packages only have 0.15.10
        initMetadata = Map.fromFoldable
          [ Utils.unsafeMetadata "prelude" [ Tuple "5.0.0" [ "0.15.10" ], Tuple "6.0.0" [ "0.15.10" ] ]
          , Utils.unsafeMetadata "leaf-dep" [ Tuple "4.0.0" [ "0.15.10" ], Tuple "6.0.0" [ "0.15.10" ] ]
          , Utils.unsafeMetadata "mid-pkg" [ Tuple "1.0.0" [ "0.15.10" ] ]
          , Utils.unsafeMetadata "top-pkg" [ Tuple "1.0.0" [ "0.15.10" ] ]
          ]

      metadataRef <- liftEffect $ Ref.new initMetadata
      manifests <- liftEffect $ ManifestSnapshot.fromIndex cascadeIndex

      let
        step name version dependencies = do
          -- Simulate runMatrixJob completing: add 0.15.11 to metadata
          liftEffect $ addCompilerToMetadata metadataRef name version compiler_0_15_11
          currentMetadata <- liftEffect $ Ref.read metadataRef
          compilerIndex <- unsafeFromRight <$> liftEffect (ManifestSnapshot.compilerIndex manifests allCompilers currentMetadata)
          let snapshot = { compilerIndex, manifests, metadata: currentMetadata, compilers: allCompilers }
          let solverData = { snapshot, compiler: compiler_0_15_11, name, version, dependencies }
          runSolver solverData

      -- Wave 0: leaves complete
      -- prelude@5.0.0 -> should find leaf-dep@4.0.0 (prelude >=4.0.0 <6.0.0 includes 5.0.0)
      r1 <- step preludeName prelude5Version Map.empty
      let r1Names = Set.map _.name r1
      unless (Set.member leafDepName r1Names) do
        Assert.fail $ "Step 1: Expected leaf-dep in cascade from prelude@5.0.0, got: "
          <> show (Set.map PackageName.print r1Names)

      -- prelude@6.0.0 -> should try leaf-dep@6.0.0 and top-pkg, but they can't solve yet
      _r2 <- step preludeName preludeVersion Map.empty

      -- Old dep path resolves first
      -- leaf-dep@4.0.0 -> should find mid-pkg@1.0.0 (leaf-dep >=4.0.0 <7.0.0)
      r3 <- step leafDepName leafDep4Version (depsOf leafDep4Manifest)
      let r3Names = Set.map _.name r3
      unless (Set.member midPkgName r3Names) do
        Assert.fail $ "Step 3: Expected mid-pkg in cascade from leaf-dep@4.0.0, got: "
          <> show (Set.map PackageName.print r3Names)

      -- mid-pkg@1.0.0 -> tries top-pkg, but top-pkg needs leaf-dep@6.0.0 which isn't ready
      r4 <- step midPkgName midPkgVersion (depsOf midPkgManifest)
      let r4Names = Set.map _.name r4
      when (Set.member topPkgName r4Names) do
        Assert.fail "Step 4: top-pkg should NOT be enqueued yet (leaf-dep@6.0.0 not ready)"

      -- New dep path resolves later
      -- leaf-dep@6.0.0 -> finds mid-pkg (already has compiler) -> PROPAGATES through ->
      -- finds top-pkg -> solver now succeeds because leaf-dep@6.0.0 is ready
      r5 <- step leafDepName leafDep6Version (depsOf leafDep6Manifest)
      let r5Names = Set.map _.name r5
      unless (Set.member topPkgName r5Names) do
        Assert.fail $ "Step 5: Expected top-pkg via propagation through mid-pkg, got: "
          <> show (Set.map PackageName.print r5Names)

    Spec.it "preserves queued plans on interruption and resumes without duplicates" do
      initial <- liftEffect $ setup [ "0.15.10" ]
      let index = Utils.fromRight "Invalid test index" $ ManifestIndex.insert ManifestIndex.ConsiderRanges leafDep6Manifest initial.index
      manifests <- liftEffect $ ManifestSnapshot.fromIndex index
      let
        metadata = Map.union initial.metadata $ Map.fromFoldable
          [ Utils.unsafeMetadata "leaf-dep" [ Tuple "6.0.0" [ "0.15.10" ] ] ]
        compiler12 = Utils.unsafeVersion "0.15.12"
        compilers = Utils.unsafeNonEmptyArray [ compiler_0_15_10, compiler_0_15_11, compiler12 ]
        snapshot = { compilerIndex: Solver.buildCompilerIndex compilers index metadata, manifests, metadata, compilers }
        solverData = initial.solverData { snapshot = snapshot }
        expected name version compiler resolutions = { name, version, compiler, resolutions }
        cases =
          [ { solve: MatrixBuilder.solveForAllCompilers
            , plans:
                [ expected preludeName preludeVersion compiler_0_15_10 Map.empty
                , expected preludeName preludeVersion compiler12 Map.empty
                ]
            }
          , { solve: MatrixBuilder.solveDependantsForCompiler
            , plans:
                [ expected effectName (Utils.unsafeVersion "4.0.0") compiler_0_15_11 (Map.singleton preludeName preludeVersion)
                , expected leafDepName leafDep6Version compiler_0_15_11 (Map.singleton preludeName preludeVersion)
                ]
            }
          ]
      for_ cases \{ solve, plans } -> liftAff $ withDatabaseAff \db -> do
        let
          enqueue { name, version, compiler, resolutions } = Eff.liftEffect $ void $ SQLite.insertMatrixJob db
            { packageName: name, packageVersion: version, compilerVersion: compiler, payload: resolutions }
          queued = liftEffect $ SQLite.selectJobs db { since: bottom, until: top, order: ASC, includeCompleted: false }
        interrupted <- Aff.attempt $ runBaseEffects $ solve solverData \plan -> do
          enqueue plan
          Eff.fail "interrupted"
        case interrupted of
          Left error | Aff.message error == "interrupted" -> pure unit
          _ -> Assert.fail "Expected scheduling to be interrupted after its first enqueue."
        partial <- queued
        Assert.shouldEqual (Array.length partial.jobs) 1
        -- A retry must retain the original job, enqueue the remaining plan,
        -- and preserve the compiler and complete dependency resolutions.
        runBaseEffects $ solve solverData enqueue
        complete <- queued
        let
          actual = Array.mapMaybe
            ( case _ of
                MatrixJob j -> Just $ expected j.packageName j.packageVersion j.compilerVersion j.payload
                _ -> Nothing
            )
            complete.jobs
        unless (Array.null complete.failed && Array.length actual == 2 && Set.fromFoldable actual == Set.fromFoldable plans) do
          Assert.fail "Expected exactly the two solved build plans, without duplicates or altered resolutions."
        unless (all (\old -> Array.any (\new -> (V1.jobInfo new).jobId == (V1.jobInfo old).jobId) complete.jobs) partial.jobs) do
          Assert.fail "Retry replaced a previously queued job."

  where
  preludeName = Utils.unsafePackageName "prelude"
  effectName = Utils.unsafePackageName "effect"

  compiler_0_15_10 = Utils.unsafeVersion "0.15.10"
  compiler_0_15_11 = Utils.unsafeVersion "0.15.11"
  allCompilers = Utils.unsafeNonEmptyArray [ compiler_0_15_10, compiler_0_15_11 ]

  preludeVersion = Utils.unsafeVersion "6.0.0"

  preludeManifest = Utils.unsafeManifest "prelude" "6.0.0" []
  effectManifest = Utils.unsafeManifest "effect" "4.0.0"
    [ Tuple "prelude" ">=6.0.0 <7.0.0" ]

  -- | Set up a test scenario where prelude@6.0.0 (no deps) has completed its
  -- | matrix job for 0.15.11, and effect@4.0.0 (depends on prelude) has the
  -- | given compilers in its metadata.
  setup effectCompilers = do
    let
      index = Utils.fromRight "Failed to build ManifestIndex" do
        ManifestIndex.insert ManifestIndex.ConsiderRanges preludeManifest ManifestIndex.empty
          >>= ManifestIndex.insert ManifestIndex.ConsiderRanges effectManifest

      -- prelude must include 0.15.11 in its compilers because this test
      -- simulates the state AFTER prelude's own matrix job has completed.
      -- In the real flow: runMatrixJob writes the new compiler into the
      -- parent's metadata (MatrixBuilder.purs:82-91), then the executor
      -- rebuilds the CompilerIndex from current metadata before calling
      -- solveDependantsForCompiler. Without 0.15.11 here, the solver
      -- would compute purs >=0.15.10 <0.15.11 for prelude, excluding
      -- the target compiler from effect's build plan.
      metadata = Map.fromFoldable
        [ Utils.unsafeMetadata "prelude" [ Tuple "6.0.0" [ "0.15.10", "0.15.11" ] ]
        , Utils.unsafeMetadata "effect" [ Tuple "4.0.0" effectCompilers ]
        ]

      compilerIndex = Solver.buildCompilerIndex allCompilers index metadata
    manifests <- ManifestSnapshot.fromIndex index
    let
      snapshot = { compilerIndex, manifests, metadata, compilers: allCompilers }

      solverData =
        { snapshot
        , compiler: compiler_0_15_11
        , name: preludeName
        , version: preludeVersion
        , dependencies: Map.empty
        }

    pure { solverData, index, metadata }

  -- Cascade test: package graph with transitive version conflict
  leafDepName = Utils.unsafePackageName "leaf-dep"
  midPkgName = Utils.unsafePackageName "mid-pkg"
  topPkgName = Utils.unsafePackageName "top-pkg"

  prelude5Version = Utils.unsafeVersion "5.0.0"
  leafDep4Version = Utils.unsafeVersion "4.0.0"
  leafDep6Version = Utils.unsafeVersion "6.0.0"
  midPkgVersion = Utils.unsafeVersion "1.0.0"

  prelude5Manifest = Utils.unsafeManifest "prelude" "5.0.0" []
  leafDep4Manifest = Utils.unsafeManifest "leaf-dep" "4.0.0"
    [ Tuple "prelude" ">=4.0.0 <6.0.0" ]
  leafDep6Manifest = Utils.unsafeManifest "leaf-dep" "6.0.0"
    [ Tuple "prelude" ">=6.0.0 <7.0.0" ]
  midPkgManifest = Utils.unsafeManifest "mid-pkg" "1.0.0"
    [ Tuple "leaf-dep" ">=4.0.0 <7.0.0" ]
  topPkgManifest = Utils.unsafeManifest "top-pkg" "1.0.0"
    [ Tuple "mid-pkg" ">=1.0.0 <2.0.0"
    , Tuple "prelude" ">=6.0.0 <7.0.0"
    ]

  depsOf (Manifest m) = m.dependencies

  addCompilerToMetadata :: Ref (Map PackageName Metadata) -> PackageName -> Version -> Version -> Effect Unit
  addCompilerToMetadata ref name version compiler = do
    Ref.modify_ (Map.update (Just <<< addCompiler version compiler) name) ref

  addCompiler :: Version -> Version -> Metadata -> Metadata
  addCompiler version compiler (Metadata m) = Metadata $ m
    { published = Map.update
        ( \entry -> Just $ entry
            { compilers = Utils.unsafeNonEmptyArray
                (NonEmptyArray.toArray entry.compilers <> [ compiler ])
            }
        )
        version
        m.published
    }

  runSolver solverData = liftAff do
    emitted <- liftEffect $ Ref.new Set.empty
    runBaseEffects $ MatrixBuilder.solveDependantsForCompiler solverData \plan ->
      Eff.liftEffect $ Ref.modify_ (Set.insert plan) emitted
    liftEffect $ Ref.read emitted
