-- | This script checks for new package versions by fetching commits from the last
-- | 24 hours for all packages in the registry. When a recent commit is found that
-- | corresponds to an unpublished version tag, it submits a publish job to the
-- | registry API.
-- |
-- | Run via Nix:
-- |   nix run .#daily-importer -- --dry-run     # Log what would be submitted
-- |   nix run .#daily-importer -- --submit      # Actually submit to the API
-- |
-- | Required environment variables:
-- |   GITHUB_TOKEN - GitHub API token for fetching commits and tags
-- |   REGISTRY_API_URL - Registry API URL (default: https://registry.purescript.org)
module Registry.Scripts.DailyImporter where

import Registry.App.Prelude

import ArgParse.Basic (ArgParser)
import ArgParse.Basic as Arg
import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Array as Array
import Data.Codec.JSON as CJ
import Data.DateTime (DateTime)
import Data.DateTime as DateTime
import Data.Map as Map
import Data.Set as Set
import Data.String as String
import Data.Time.Duration (Hours(..))
import Effect.Aff as Aff
import Effect.Class.Console as Console
import Fetch (Method(..))
import Fetch as Fetch
import Iris.Effect (class Has, type (&))
import Iris.Effect.Assembly as Assembly
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import JSON as JSON
import Node.Path as Path
import Node.Process as Process
import Registry.API.V1 as V1
import Registry.App.CLI.Git as Git
import Registry.App.Effect.Env as Env
import Registry.App.Effect.GitHub (GitHub, GitHubEnv)
import Registry.App.Effect.GitHub as GitHub
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Effect.Registry (RegistryRead)
import Registry.App.Effect.Registry as Registry
import Registry.App.Iris.Aff as Iris
import Registry.App.Legacy.LenientVersion as LenientVersion
import Registry.Foreign.Octokit as Octokit
import Registry.Location (Location(..))
import Registry.Operation as Operation
import Registry.PackageName as PackageName

data Mode = DryRun | Submit

derive instance Eq Mode

parser :: ArgParser Mode
parser = Arg.choose "command"
  [ Arg.flag [ "dry-run" ]
      "Log what would be submitted without actually calling the API."
      $> DryRun
  , Arg.flag [ "submit" ]
      "Submit publish jobs to the registry API."
      $> Submit
  ]

main :: Effect Unit
main = launchAff_ do
  args <- Array.drop 2 <$> liftEffect Process.argv

  let description = "Check for new package versions and submit publish jobs to the registry API."
  mode <- case Arg.parseArgs "daily-importer" description parser args of
    Left err -> Console.log (Arg.printArgError err) *> liftEffect (Process.exit' 1)
    Right command -> pure command

  Env.loadEnvFile ".env"
  resourceEnv <- Env.lookupResourceEnv
  token <- Env.lookupRequired Env.githubToken

  githubCacheRef <- GitHub.newCacheRef
  registryCacheRef <- Registry.newCacheRef
  let cache = Path.concat [ scratchDir, ".cache" ]

  octokit <- Octokit.newOctokit token resourceEnv.githubApiUrl
  debouncer <- Registry.newDebouncer

  let
    githubEnv = { octokit, cache, ref: githubCacheRef, githubApiUrl: resourceEnv.githubApiUrl }

    registryEnv :: Registry.RegistryEnv
    registryEnv =
      { jobId: Nothing
      , pull: Git.Autostash
      , write: Registry.ReadOnly
      , repos: Registry.defaultRepos
      , workdir: scratchDir
      , debouncer
      , cacheRef: registryCacheRef
      }

  runDailyImport Verbose registryEnv githubEnv mode resourceEnv.registryApiUrl >>= case _ of
    Left err -> do
      Console.error $ "Error: " <> err
      liftEffect $ Process.exit' 1
    Right _ -> pure unit

runDailyImport :: LogVerbosity -> Registry.RegistryEnv -> GitHubEnv -> Mode -> URL -> Aff (Either String Unit)
runDailyImport verbosity registryEnv githubEnv mode url = do
  let
    services = Assembly.closed Assembly.do
      Assembly.provide (Log.terminal verbosity)
      Assembly.service (Registry.liveRead registryEnv)
      Assembly.service (GitHub.live githubEnv)
  Iris.toAff $ Assembly.run services (importDaily nowUTC mode url)

importDaily :: forall s. Has (RegistryRead & GitHub & Log) s => Effect DateTime -> Mode -> URL -> Eff s String Unit
importDaily clock mode registryApiUrl = do
  Log.info "Daily Importer: checking for new package versions..."

  now <- Eff.liftEffect clock
  let since = fromMaybe now $ DateTime.adjust (Hours (-24.0)) now

  allMetadata <- Registry.readAllMetadata
  let packages = Map.toUnfoldable allMetadata :: Array (Tuple PackageName Metadata)

  Log.info $ "Checking " <> show (Array.length packages) <> " packages for commits in the last 24 hours..."

  submitted <- for packages \(Tuple name (Metadata metadata)) -> do
    case metadata.location of
      Git _ -> pure 0 -- Skip non-GitHub packages for now
      GitHub { owner, repo } -> do
        let address = { owner, repo }
        -- First, check if there are any recent commits
        Eff.attempt (GitHub.listCommitsSince address since) >>= case _ of
          Left err -> do
            Log.debug $ "Failed to fetch commits for " <> PackageName.print name <> ": " <> Octokit.printGitHubError err
            pure 0
          Right [] -> do
            -- No recent commits, skip fetching tags
            Log.debug $ "No recent commits for " <> PackageName.print name
            pure 0
          Right recentCommitShas -> do
            let recentShas = Set.fromFoldable recentCommitShas
            -- There are recent commits, now fetch tags to see if any point to them
            Eff.attempt (GitHub.listTags address) >>= case _ of
              Left err -> do
                Log.debug $ "Failed to fetch tags for " <> PackageName.print name <> ": " <> Octokit.printGitHubError err
                pure 0
              Right tags -> do
                Log.debug $ "Fetched " <> show (Array.length tags) <> " tags for " <> PackageName.print name <> ": " <> String.joinWith ", " (map _.name tags)
                let
                  publishedVersions = combinedPublishedVersions { published: metadata.published, unpublished: metadata.unpublished }
                  newVersions = findNewVersions tags recentShas publishedVersions

                -- Submit publish jobs for new versions
                count <- for newVersions \{ version, ref } -> do
                  submitPublishJob mode registryApiUrl name version ref

                pure $ Array.length $ Array.filter identity count

  let totalSubmitted = Array.foldl (+) 0 submitted
  Log.info $ "Daily Importer complete. Submitted " <> show totalSubmitted <> " publish jobs."

-- | Combine published and unpublished versions into a set
combinedPublishedVersions :: forall a b. { published :: Map Version a, unpublished :: Map Version b } -> Set Version
combinedPublishedVersions metadata = Set.fromFoldable $ Map.keys metadata.published <> Map.keys metadata.unpublished

-- | Find new version tags that point to recent commits and haven't been published
findNewVersions :: Array Octokit.Tag -> Set String -> Set Version -> Array { version :: Version, ref :: String }
findNewVersions tags recentShas publishedVersions = Array.catMaybes $ tags <#> \tag ->
  case LenientVersion.parse tag.name of
    Left _ -> Nothing -- Not a valid version tag
    Right result -> do
      let version = LenientVersion.version result
      if not (Set.member tag.sha recentShas) then Nothing -- Tag doesn't point to a recent commit
      else if Set.member version publishedVersions then Nothing -- Already published
      else Just { version, ref: tag.name }

-- | Submit a publish job for a new package version. The compiler is not specified; the registry
-- | API will discover the latest compatible compiler based on the package's dependencies.
submitPublishJob :: forall s e. Has Log s => Mode -> URL -> PackageName -> Version -> String -> Eff s e Boolean
submitPublishJob mode registryApiUrl name version ref = do
  let formatted = formatPackageVersion name version

  let
    payload :: Operation.PublishData
    payload =
      { name
      , version
      , location: Nothing -- Use current metadata location at publish time
      , ref
      , compiler: Nothing -- Let the API discover the latest compatible compiler
      , resolutions: Nothing
      }

  case mode of
    DryRun -> do
      Log.info $ "[DRY RUN] Would submit publish job for " <> formatted
      pure true

    Submit -> do
      Log.info $ "Submitting publish job for " <> formatted
      result <- Iris.fromAff $ submitJob (registryApiUrl <> "/v1/publish") payload
      case result of
        Left err -> do
          Log.error $ "Failed to submit publish job for " <> formatted <> ": " <> err
          pure false
        Right { jobId } -> do
          Log.info $ "Submitted publish job " <> unwrap jobId <> " for " <> formatted
          pure true

-- | Submit a job to the registry API
submitJob :: String -> Operation.PublishData -> Aff (Either String V1.JobCreatedResponse)
submitJob url payload = do
  let body = JSON.print $ CJ.encode Operation.publishCodec payload
  result <- Aff.attempt $ Fetch.fetch url
    { method: POST
    , headers: { "Content-Type": "application/json" }
    , body
    }
  case result of
    Left err -> pure $ Left $ "Network error: " <> Aff.message err
    Right response -> do
      responseBody <- response.text
      if response.status >= 200 && response.status < 300 then
        case JSON.parse responseBody >>= \json -> lmap CJ.DecodeError.print (CJ.decode V1.jobCreatedResponseCodec json) of
          Left err -> pure $ Left $ "Failed to parse response: " <> err
          Right r -> pure $ Right r
      else
        pure $ Left $ "HTTP " <> show response.status <> ": " <> responseBody
