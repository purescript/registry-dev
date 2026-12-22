-- | An effect for fetching packages from their specified location in a manifest.
module Registry.App.Effect.Source where

import Registry.App.Prelude

import Data.Array as Array
import Data.DateTime (DateTime)
import Data.String as String
import Data.Time.Duration (Milliseconds(..))
import Effect.Aff as Aff
import Effect.Now as Now
import Iris.Effect (class Has, type (&), None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Fiber as Fiber
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.App.CLI.Git as Git
import Registry.App.CLI.Tar as Tar
import Registry.App.Effect.GitHub (GitHub)
import Registry.App.Effect.GitHub as GitHub
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Http as Http
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Retry as Retry
import Registry.App.Legacy.Types (RawVersion(..))
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Octokit as Octokit
import Registry.Foreign.Tar as Foreign.Tar
import Registry.Location as Location

-- | An effect for fetching package sources
newtype Source = Source (FilePath -> Location -> String -> Eff None FetchError FetchedSource)

type FetchedSource = { path :: FilePath, published :: DateTime }

data FetchError
  = GitHubOnly
  | NoSubdir
  | InaccessibleRepo Octokit.Address
  -- | A transient network error occurred (timeout, DNS failure, etc.). The caller should retry later.
  | TransientError { owner :: String, repo :: String, message :: String }
  | NoToplevelDir
  | Fatal String

printFetchError :: FetchError -> String
printFetchError = case _ of
  GitHubOnly -> "Packages are only allowed to come from GitHub for now. See issue #15."
  NoSubdir -> "Monorepos and the `subdir` key are not supported yet. See issue #16."
  InaccessibleRepo { owner, repo } -> "Repository located at https://github.com/" <> owner <> "/" <> repo <> ".git is inaccessible or does not exist."
  TransientError { owner, repo, message } -> "Transient error accessing repository " <> owner <> "/" <> repo <> ": " <> message <> ". This may succeed on retry."
  NoToplevelDir -> "Downloaded tarball has no top-level directory."
  Fatal err -> "Unrecoverable error. " <> err

-- | Fetch the provided location to the provided destination path.
fetch :: forall s. Has Source s => FilePath -> Location -> String -> Eff s FetchError FetchedSource
fetch destination location ref = Eff.call \(Source run) -> run destination location ref

-- | Download package source to the file system.
live :: forall s e. Has (GitHub & Log) s => Eff s e Source
live = do
  services <- Eff.capture @(GitHub & Log)
  pure $ Source \destination location ref -> Eff.provide services do
    Log.info $ "Fetching " <> printJson Location.codec location
    case location of
      Git _ -> do
        -- TODO: Support non-GitHub packages. Remember subdir when doing so. (See #15)
        Eff.fail GitHubOnly

      GitHub { owner, repo, subdir } -> do
        -- TODO: Support subdir. In the meantime, we verify subdir is not present. (See #16)
        when (isJust subdir) $ Eff.fail NoSubdir

        case pursPublishMethod of
          -- This needs to be removed so that we can support non-GitHub packages (#15)
          -- and monorepo packages (#16).
          --
          -- However, the PureScript compiler requires packages to be a Git repo
          -- with a tag checked out. Until we can replace using the compiler's
          -- 'publish' command for docs we have to use this hacky checkout.
          LegacyPursPublish -> do
            Log.debug $ "Using legacy Git clone to fetch package source at tag: " <> show { owner, repo, ref }

            let
              cloneUrl =
                Array.fold [ "https://github.com/", owner, "/", repo ]

            Log.debug $ "Verifying repository is accessible: " <> cloneUrl
            Eff.attempt (Git.gitRepoIsAccessible cloneUrl) >>= case _ of
              Right Git.RepoAccessible -> pure unit
              Right Git.RepoNotFound -> do
                Log.error $ "Repository " <> owner <> "/" <> repo <> " does not exist or is private."
                Eff.fail $ InaccessibleRepo { owner, repo }
              Left err -> do
                Log.error $ "Repository " <> owner <> "/" <> repo <> " could not be reached due to a transient error: " <> err
                Eff.fail $ TransientError { owner, repo, message: err }

            let
              repoDir = Path.concat [ destination, repo <> "-" <> ref ]

              -- We disable Git LFS smudging because package sources should not
              -- contain large binary files. This avoids downloading LFS objects
              -- from misconfigured packages.
              cloneArgs =
                [ "-c"
                , "filter.lfs.smudge=cat"
                , "-c"
                , "filter.lfs.process=cat"
                , "clone"
                , cloneUrl
                , "--branch"
                , ref
                , "--single-branch"
                , "-c"
                , "advice.detachedHead=false"
                , repoDir
                ]

              -- A timed-out clone must release the checkout before the next attempt.
              cleanup _ Fiber.Cancelled = Iris.fromAff (FS.Extra.remove repoDir)
              cleanup _ _ = pure unit
              retryable _ Retry.TimedOut = true
              retryable _ _ = false
              clonePackageAtTag = Retry.run (Milliseconds 15_000.0) retryable $
                Eff.bracketExit (pure unit) cleanup \_ ->
                  Iris.fromAff (Git.gitCLI cloneArgs Nothing) >>= either Eff.fail pure

            Eff.attempt clonePackageAtTag >>= case _ of
              Right _ -> Log.debug $ "Cloned package source to " <> repoDir
              Left failure -> do
                let
                  error = case failure of
                    Retry.TimedOut -> "Timed out attempting to clone git tag: " <> cloneUrl <> " " <> ref
                    Retry.Rejected err -> err
                Log.warn $ "Git clone command failed:\n  " <> String.joinWith " " (Array.cons "git" cloneArgs)
                Log.error $ "Failed to clone git tag: " <> error

                -- We'll receive this message if we try to clone a repo which doesn't
                -- exist, which is interpreted as an attempt to fetch a private repo.
                let missingRepoErr = "fatal: could not read Username for 'https://github.com': terminal prompts disabled"

                if String.contains (String.Pattern missingRepoErr) error then
                  Eff.fail $ InaccessibleRepo { owner, repo }
                else
                  Eff.fail $ Fatal $ "Failed to clone repository " <> owner <> "/" <> repo <> " at ref " <> ref <> ": " <> error

            Log.debug $ "Getting published time..."
            publishedTime <- Eff.liftEffect Now.nowDateTime
            pure { path: repoDir, published: publishedTime }

          -- This method is not currently used (see the comment on LegacyPursPublish),
          -- but it's implemented here to demonstrate what we should do once we no
          -- longer have to check out the repository.
          PursPublish -> do
            Log.debug $ "Using GitHub API to fetch package source at tag " <> show { owner, repo, ref }
            commitDate <- do
              let upstream = owner <> "/" <> repo
              commit <- Eff.attempt (GitHub.getRefCommit { owner, repo } (RawVersion ref)) >>= case _ of
                Left githubError -> do
                  Log.error $ "Failed to fetch " <> upstream <> " at ref " <> ref <> ": " <> Octokit.printGitHubError githubError
                  Eff.fail $ Fatal $ "Failed to fetch commit data associated with " <> upstream <> " at ref " <> ref
                Right result -> pure result
              Eff.attempt (GitHub.getCommitDate { owner, repo } commit) >>= case _ of
                Left githubError -> do
                  Log.error $ "Failed to fetch " <> upstream <> " at commit " <> commit <> ": " <> Octokit.printGitHubError githubError
                  Eff.fail $ Fatal $ "Unable to get published time for commit " <> commit <> " associated with the given ref " <> ref
                Right a -> pure a

            let tarballName = ref <> ".tar.gz"
            let absoluteTarballPath = Path.concat [ destination, tarballName ]
            let archiveUrl = "https://github.com/" <> owner <> "/" <> repo <> "/archive/" <> tarballName
            Log.debug $ "Fetching tarball from GitHub: " <> archiveUrl

            buffer <- Eff.catch (Http.download archiveUrl) \err -> do
              Log.error $ "Failed to download " <> archiveUrl <> ": " <> err
              Eff.fail $ Fatal $ "Could not download " <> archiveUrl
            Eff.catch (Iris.tryAff (FS.Aff.writeFile absoluteTarballPath buffer)) \err -> do
              Log.error $ "Downloaded " <> archiveUrl <> " but failed to write it to the file at path " <> absoluteTarballPath <> ":\n" <> Aff.message err
              Eff.fail $ Fatal $ "Could not download " <> archiveUrl <> " due to an internal error."
            Log.debug $ "Tarball downloaded to " <> absoluteTarballPath

            Log.debug "Verifying tarball..."
            Eff.liftEffect (Foreign.Tar.getToplevelDir absoluteTarballPath) >>= case _ of
              Nothing ->
                Eff.fail NoToplevelDir
              Just path -> do
                Log.debug "Extracting the tarball..."
                Eff.mapError Fatal $ Tar.extract { cwd: destination, archive: tarballName }
                pure { path, published: commitDate }
