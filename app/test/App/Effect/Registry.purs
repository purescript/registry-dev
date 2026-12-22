module Test.Registry.App.Effect.Registry (spec) where

import Registry.App.Prelude

import Data.Array as Array
import Data.Map as Map
import Effect.Aff as Aff
import Effect.Ref as Ref
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment ((&))
import Iris.Effect.Environment as Environment
import Node.Path as Path
import Registry.API.V1 (JobId(..))
import Registry.App.CLI.Git as Git
import Registry.App.Effect.GitHub as GitHub
import Registry.App.Effect.Log (Log(..))
import Registry.App.Effect.Registry (WriteMode(..))
import Registry.App.Effect.Registry as Registry
import Registry.App.Iris.Aff as Iris
import Registry.App.ManifestSnapshot as ManifestSnapshot
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Octokit as Octokit
import Registry.Foreign.Tmp as Tmp
import Registry.ManifestIndex as ManifestIndex
import Registry.Metadata (Metadata(..))
import Registry.Metadata as Metadata
import Registry.Test.Assert as Assert
import Registry.Test.Fixtures (defaultHash, defaultLocation)
import Registry.Test.Utils (unsafeDateTime, unsafeManifest, unsafeNonEmptyArray, unsafePackageName, unsafeVersion)
import Test.Spec as Spec

spec :: Spec.Spec Unit
spec = do
  Spec.it "appends the executing job ID to commit messages" do
    let message = "Update metadata for prelude"
    Registry.appendJobIdToCommitMessage Nothing message `Assert.shouldEqual` message
    Registry.appendJobIdToCommitMessage (Just (JobId "job-123")) message `Assert.shouldEqual`
      "Update metadata for prelude\n\nJob ID: job-123"

  Spec.it "resumes manifest removal without deleting a different version or breaking dependents" do
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \tmp -> do
      let
        dir = Path.concat [ tmp, "registry-index" ]
        name = unsafePackageName "prelude"
        version = unsafeVersion "6.0.1"
        dependent = unsafePackageName "effect"
        effect = unsafeManifest "effect" "4.0.0" [ Tuple "prelude" ">=6.0.0 <7.0.0" ]
        githubApiUrl = "http://127.0.0.1"
      for_
        [ unsafeManifest "prelude" "5.0.0" []
        , unsafeManifest "prelude" "6.0.1" []
        ]
        \manifest -> ManifestIndex.insertIntoEntryFile dir manifest >>= Assert.shouldEqualRight unit
      now <- nowUTC
      debouncer <- liftEffect $ Ref.new (Map.singleton dir now)
      cacheRef <- Registry.newCacheRef
      ref <- GitHub.newCacheRef
      octokit <- Octokit.newOctokit (Octokit.GitHubToken "test") githubApiUrl
      let
        env = { jobId: Nothing, repos: Registry.defaultRepos, workdir: tmp, pull: Git.ForceClean, write: ReadOnly, debouncer, cacheRef }
        logger = mempty :: Log
      result <- Iris.toAff do
        reader <- Eff.provide (Environment.singleton logger) (Registry.liveRead env)
        github <- Eff.provide (Environment.singleton logger) (GitHub.live { ref, cache: tmp, octokit, githubApiUrl })
        writer <- Eff.provide (reader & github & logger) (Registry.liveWrite env)
        Eff.provide (reader & writer) do
          let dependants = Registry.readManifestSnapshot <#> \snapshot -> Array.fromFoldable (ManifestSnapshot.dependants snapshot name version)
          before <- dependants
          Registry.writeManifest effect
          inserted <- dependants
          blocked <- Eff.attempt $ Registry.deleteManifest name version
          Registry.deleteManifest dependent (unsafeVersion "4.0.0")
          removed <- dependants
          Registry.deleteManifest dependent (unsafeVersion "4.0.0")
          Registry.deleteManifest name version
          Registry.deleteManifest name version
          remaining <- Registry.readAllManifests
          pure { before, inserted, removed, blocked: not (isRight blocked), remaining: ManifestIndex.toArray remaining }
      Assert.shouldEqualRight { before: [], inserted: [ effect ], removed: [], blocked: true, remaining: [ unsafeManifest "prelude" "5.0.0" [] ] } result

  Spec.it "only commits or pushes the requested manifest removal, even after an interrupted unpublish" do
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \tmp -> do
      let
        dir = Path.concat [ tmp, "registry-index" ]
        remote = Path.concat [ tmp, "upstream.git" ]
        git args = Git.gitCLI args (Just dir) >>= either (Aff.throwError <<< Aff.error) pure
        upstream args = git ([ "--git-dir", remote ] <> args)
        prelude = unsafePackageName "prelude"
        effect = unsafePackageName "effect"
        version = unsafeVersion "6.0.1"
        old = unsafeVersion "5.0.0"
        dependent = unsafeVersion "4.0.0"
        preludePath = ManifestIndex.packageEntryFilePath prelude
        effectPath = ManifestIndex.packageEntryFilePath effect
        remove name release = ManifestIndex.removeFromEntryFile dir name release >>= Assert.shouldEqualRight unit
        token = Octokit.GitHubToken "fixture"
        committer = Git.pacchettibottiCommitter token
        repos = Registry.defaultRepos { manifestIndex = { owner: "test", repo: "fixture" } }
        Git.AuthOrigin url = Git.mkAuthOrigin repos.manifestIndex committer
        githubApiUrl = "http://127.0.0.1"
      for_
        [ unsafeManifest "prelude" "5.0.0" []
        , unsafeManifest "prelude" "6.0.1" []
        , unsafeManifest "effect" "4.0.0" [ Tuple "prelude" ">=6.0.0 <7.0.0" ]
        ]
        \manifest -> ManifestIndex.insertIntoEntryFile dir manifest >>= Assert.shouldEqualRight unit
      for_
        [ [ "init", "-b", "main" ]
        , [ "init", "--bare", "-b", "main", remote ]
        , [ "config", "user.name", "Fixture" ]
        , [ "config", "user.email", "fixture@example.com" ]
        , [ "config", "protocol.https.allow", "never" ]
        , [ "config", "url." <> remote <> ".insteadOf", url ]
        , [ "remote", "add", "origin", remote ]
        , [ "add", "." ]
        , [ "commit", "-m", "Initial manifests" ]
        , [ "push", "-u", "origin", "main" ]
        ]
        (void <<< git)
      initial <- upstream [ "rev-parse", "HEAD" ]
      debouncer <- Registry.newDebouncer
      cacheRef <- Registry.newCacheRef
      ref <- GitHub.newCacheRef
      octokit <- Octokit.newOctokit token githubApiUrl
      let
        env = { jobId: Nothing, repos, workdir: tmp, pull: Git.ForceClean, write: CommitAs committer, debouncer, cacheRef }
        logger = mempty :: Log
        run name release = Iris.toAff do
          reader <- Eff.provide (Environment.singleton logger) (Registry.liveRead env)
          github <- Eff.provide (Environment.singleton logger) (GitHub.live { ref, cache: tmp, octokit, githubApiUrl })
          writer <- Eff.provide (reader & github & logger) (Registry.liveWrite env)
          Eff.provide (Environment.singleton writer) (Registry.deleteManifest name release)
        blocked = do
          before <- git [ "status", "--porcelain" ]
          run prelude version >>= Assert.shouldEqual (Left "Cannot remove prelude@6.0.1 with unrelated local changes.")
          git [ "status", "--porcelain" ] >>= Assert.shouldEqual before
          upstream [ "rev-parse", "HEAD" ] >>= Assert.shouldEqual initial

      -- The upstream still needs prelude, even if the dependent is missing locally.
      remove effect dependent
      blocked
      remove prelude version
      blocked
      void $ git [ "add", effectPath ]
      blocked
      void $ git [ "restore", "--", preludePath ]
      blocked
      void $ git [ "commit", "-m", "Remove effect" ]
      blocked

      -- Recover a pending push, an unstaged rewrite and a staged file deletion.
      run effect dependent >>= Assert.shouldEqualRight unit
      upstream [ "ls-tree", "-r", "--name-only", "HEAD" ] >>= Assert.shouldEqual preludePath
      remove prelude version
      run prelude old >>= Assert.shouldEqual (Left "Cannot remove prelude@5.0.0 with unrelated local changes.")
      run prelude version >>= Assert.shouldEqualRight unit
      remaining <- upstream [ "show", "HEAD:" <> preludePath ]
      Assert.shouldEqualRight (unsafeNonEmptyArray [ unsafeManifest "prelude" "5.0.0" [] ]) (ManifestIndex.parseEntry remaining)
      void $ git [ "rm", preludePath ]
      run prelude old >>= Assert.shouldEqualRight unit
      upstream [ "ls-tree", "-r", "--name-only", "HEAD" ] >>= Assert.shouldEqual ""

  -- A single-package read must not seed the cache with a singleton map that
  -- readAllMetadata would mistake for the complete set.
  Spec.it "readMetadata does not poison AllMetadata cache for readAllMetadata" do
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \tmp -> do
      let metadataDir = Path.concat [ tmp, "registry", "metadata" ]
      FS.Extra.ensureDirectory metadataDir

      -- Write 3 metadata files to disk
      for_ packages \{ name, version, compilers } -> do
        let
          metadata = Metadata
            { location: defaultLocation
            , owners: Nothing
            , published: Map.singleton (unsafeVersion version)
                { bytes: 1000.0
                , compilers: unsafeNonEmptyArray (map unsafeVersion compilers)
                , hash: defaultHash
                , publishedTime: unsafeDateTime "2024-01-01T00:00:00.000Z"
                , ref: Nothing
                }
            , unpublished: Map.empty
            }
        liftAff $ writeJsonFile Metadata.codec (Path.concat [ metadataDir, name <> ".json" ]) metadata

      -- Set up the RegistryEnv with a pre-populated debouncer so pull
      -- returns NoChange without doing any git operations.
      now <- nowUTC
      let registryPath = Path.concat [ tmp, "registry" ]
      debouncer <- liftEffect $ Ref.new (Map.singleton registryPath now)
      cacheRef <- Registry.newCacheRef
      let
        env =
          { jobId: Nothing
          , repos:
              { registry: { owner: "test", repo: "test" }
              , manifestIndex: { owner: "test", repo: "test" }
              , legacyPackageSets: { owner: "test", repo: "test" }
              }
          , workdir: tmp
          , pull: Git.ForceClean
          , write: ReadOnly
          , debouncer
          , cacheRef
          }

      result <- Iris.toAff do
        registry <- Eff.provide (Environment.singleton (Log \_ _ -> pure unit)) (Registry.liveRead env)
        Eff.provide (Environment.singleton registry) do
          _ <- Registry.readMetadata (unsafePackageName "prelude")
          Map.size <$> Registry.readAllMetadata
      result `Assert.shouldEqual` Right 3

  where
  packages =
    [ { name: "prelude", version: "6.0.1", compilers: [ "0.15.15" ] }
    , { name: "effect", version: "4.0.0", compilers: [ "0.15.15" ] }
    , { name: "control", version: "6.0.0", compilers: [ "0.15.15" ] }
    ]
