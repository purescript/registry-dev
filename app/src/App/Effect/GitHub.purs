-- | An effect for making requests to GitHub for various resources.
module Registry.App.Effect.GitHub
  ( GitHub(..)
  , GitHubEnv
  , CacheRef
  , newCacheRef
  , live
  , getCommitDate
  , getContent
  , getJsonFile
  , getRefCommit
  , listCommitsSince
  , listTags
  , listTeamMembers
  ) where

import Registry.App.Prelude hiding (Location(..))

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Codec.JSON as CJ
import Data.Codec.JSON.Common as CJ.Common
import Data.Codec.JSON.Record as CJ.Record
import Data.DateTime (DateTime)
import Data.DateTime as DateTime
import Data.HTTP.Method (Method(..))
import Data.Map as Map
import Data.Time.Duration as Duration
import Effect.Ref as Ref
import Foreign.Object as Object
import Iris.Effect (class Has, None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import JSON as JSON
import Registry.App.Effect.Cache as Cache
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris
import Registry.App.Legacy.Types (RawVersion(..))
import Registry.Foreign.JsonRepair as JsonRepair
import Registry.Foreign.Octokit (Address, GitHubError(..), GitHubRoute(..), Octokit, Request, Tag, Team)
import Registry.Foreign.Octokit as Octokit
import Registry.Internal.Codec as Internal.Codec

newtype GitHub = GitHub
  { listTags :: Address -> Eff None GitHubError (Array Tag)
  , listCommitsSince :: Address -> DateTime -> Eff None GitHubError (Array String)
  , listTeamMembers :: Team -> Eff None GitHubError (Array String)
  , getContent :: Address -> RawVersion -> FilePath -> Eff None GitHubError String
  , getRefCommit :: Address -> RawVersion -> Eff None GitHubError String
  , getCommitDate :: Address -> String -> Eff None GitHubError DateTime
  }

-- | List all tags published to the provided repo.
listTags :: forall s. Has GitHub s => Address -> Eff s GitHubError (Array Tag)
listTags address = Eff.call \(GitHub ops) -> ops.listTags address

-- | List commits since a given date. Returns an array of commit SHAs.
listCommitsSince :: forall s. Has GitHub s => Address -> DateTime -> Eff s GitHubError (Array String)
listCommitsSince address since = Eff.call \(GitHub ops) -> ops.listCommitsSince address since

-- | List the members of the provided team. Requires that the authorization on
-- | the request has read rights for the given organization and team.
listTeamMembers :: forall s. Has GitHub s => Team -> Eff s GitHubError (Array String)
listTeamMembers team = Eff.call \(GitHub ops) -> ops.listTeamMembers team

-- | Read the content of a file in the provided repo.
getContent :: forall s. Has GitHub s => Address -> RawVersion -> FilePath -> Eff s GitHubError String
getContent address ref path = Eff.call \(GitHub ops) -> ops.getContent address ref path

-- | Read the content of a JSON file in the provided repo, decoding its contents.
getJsonFile :: forall s a. Has GitHub s => Address -> RawVersion -> CJ.Codec a -> FilePath -> Eff s GitHubError a
getJsonFile address ref codec path = do
  content <- getContent address ref path
  case JSON.parse (JsonRepair.tryRepair content) of
    Left jsonError -> Eff.fail $ DecodeError $ "Not Json: " <> jsonError
    Right json -> either (Eff.fail <<< DecodeError <<< CJ.DecodeError.print) pure (CJ.decode codec json)

-- | Get the commit SHA associated with a ref on the provided repo.
getRefCommit :: forall s. Has GitHub s => Address -> RawVersion -> Eff s GitHubError String
getRefCommit address ref = Eff.call \(GitHub ops) -> ops.getRefCommit address ref

-- | Get the published date of a commit SHA.
getCommitDate :: forall s. Has GitHub s => Address -> String -> Eff s GitHubError DateTime
getCommitDate address commitSha = Eff.call \(GitHub ops) -> ops.getCommitDate address commitSha

newtype CacheRef = CacheRef (Ref (Map String (Either GitHubError RequestResult)))

newCacheRef :: forall m. MonadEffect m => m CacheRef
newCacheRef = liftEffect $ CacheRef <$> Ref.new Map.empty

type GitHubEnv =
  { ref :: CacheRef
  , cache :: FilePath
  , octokit :: Octokit
  , githubApiUrl :: URL
  }

live :: forall s e. Has Log s => GitHubEnv -> Eff s e GitHub
live env = do
  services <- Eff.capture @Log
  pure $ GitHub
    { listTags: \address -> Eff.provide services do
        Log.debug $ "Listing tags for " <> address.owner <> "/" <> address.repo
        request env (Octokit.listTagsRequest address)
    , listCommitsSince: \address since -> Eff.provide services do
        Log.debug $ "Listing commits since " <> Internal.Codec.formatIso8601 since <> " for " <> address.owner <> "/" <> address.repo
        map _.sha <$> request env (Octokit.listCommitsSinceRequest { address, since })
    , listTeamMembers: \team -> Eff.provide services do
        Log.debug $ "Listing members of team " <> team.org <> "/" <> team.team
        map _.login <$> request env (Octokit.listTeamMembersRequest team)
    , getContent: \address (RawVersion ref) path -> Eff.provide services do
        Log.debug $ "Fetching content from " <> address.owner <> "/" <> address.repo <> " at ref " <> ref <> " at path " <> path
        result <- request env (Octokit.getContentRequest { address, ref, path })
        case Octokit.decodeBase64Content result of
          Left base64Error -> do
            Log.debug $ "Failed to decode base64-encoded file: " <> base64Error
            Eff.fail $ DecodeError base64Error
          Right decoded -> pure decoded
    , getRefCommit: \address (RawVersion ref) -> Eff.provide services do
        Log.debug $ "Fetching commit associated with ref " <> ref <> " on repository " <> address.owner <> "/" <> address.repo
        request env (Octokit.getRefCommitRequest { address, ref })
    , getCommitDate: \address commitSha -> Eff.provide services do
        Log.debug $ "Fetching commit date associated with commit sha " <> commitSha <> " on repository " <> address.owner <> "/" <> address.repo
        request env (Octokit.getCommitDateRequest { address, commitSha })
    }

-- | Cache GET requests in memory with the filesystem as a fallback.
request :: forall s a. Has Log s => GitHubEnv -> Request a -> Eff s GitHubError a
request env@{ ref: CacheRef ref } githubRequest@{ route: route@(GitHubRoute method _ _), codec } = do
  let printedRoute = Octokit.printGitHubRoute route
  case method of
    GET | route /= Octokit.rateLimitRequest.route -> do
      now <- Eff.liftEffect nowUTC
      let
        key = "Request__" <> printedRoute
        entryCodec = CJ.Common.either Octokit.githubErrorCodec requestResultCodec
        remember entry = Eff.liftEffect $ Ref.modify_ (Map.insert printedRoute entry) ref
        delete = do
          Eff.liftEffect $ Ref.modify_ (Map.delete printedRoute) ref
          Cache.delete env.cache key
        store result = do
          let entry = result <#> \response -> { modified: now, etag: Nothing, response: CJ.encode codec response }
          remember entry
          Cache.putJson env.cache key entryCodec entry
          either Eff.fail pure result
        fetch = Eff.attempt (requestWithBackoff env githubRequest) >>= store

      entry <- Map.lookup printedRoute <$> Eff.liftEffect (Ref.read ref) >>= case _ of
        Nothing -> do
          fromDisk <- Cache.getJson env.cache key entryCodec
          for_ fromDisk remember
          pure fromDisk
        cached -> pure cached

      case entry of
        Nothing -> fetch
        Just (Left (APIError err)) | err.statusCode == 404 -> do
          Log.debug "Cached entry is a 404 error, not retrying..."
          Eff.fail $ APIError err

        Just (Left otherError) -> do
          Log.warn $ "Retrying route " <> printedRoute <> " because cache contains non-404 error:\n" <> Octokit.printGitHubError otherError
          delete
          request env githubRequest

        Just (Right prevResponse) -> case CJ.decode codec prevResponse.response of
          Left err -> do
            Log.debug $ "Could not decode previous response data using the provided codec: " <> CJ.DecodeError.print err
            Log.debug $ "This indicates an out-of-date cache entry. Clearing cache for route " <> printedRoute
            delete
            Log.debug "Retrying request..."
            request env githubRequest

          -- A 304 response confirms the cached value without consuming a request.
          -- Octokit doesn't currently provide etags, so new entries expire by age.
          Right decoded | Just etag <- prevResponse.etag -> do
            Log.debug $ "Found valid cache entry with etags for " <> printedRoute
            let headers = Object.insert "If-None-Match" etag githubRequest.headers
            Log.debug $ "Verifying cached status with headers: " <> stringifyJson (CJ.Common.foreignObject CJ.string) headers
            result <- Eff.attempt $ requestWithBackoff env (githubRequest { headers = headers })
            case result of
              Left (APIError err) | err.statusCode == 304 -> do
                Log.debug "Received confirmation of cache validity response from GitHub, returning cached value..."
                pure decoded
              Left otherError -> do
                case otherError of
                  UnexpectedError err ->
                    Log.error $ "Failed to request " <> printedRoute <> " due to an unexpected error. Writing it to cache: " <> err
                  APIError err ->
                    Log.error $ "Failed to request " <> printedRoute <> " due to an API error with status " <> show err.statusCode <> ". Writing it to cache: " <> err.message
                  DecodeError err ->
                    Log.error $ "Failed to decode response to request " <> printedRoute <> ". Writing decoding error to cache: " <> err
                store result
              Right _ -> store result

          Right _ | DateTime.diff now prevResponse.modified >= Duration.Hours 23.0 -> do
            Log.debug $ "Found cache entry but it was modified more than 23 hours ago, refetching " <> printedRoute
            fetch

          Right decoded -> do
            Log.debug $ "Found valid cache entry without etags for " <> printedRoute <> ", and within 23 hour time limit, returning value..."
            pure decoded

    _ -> do
      Log.debug $ "Not a cacheable route: " <> printedRoute <> ", requesting without the cache..."
      requestWithBackoff env githubRequest

-- | Apply exponential backoff to requests that hang, but without cancelling
-- | requests if we have reached our rate limit and have been throttled.
requestWithBackoff :: forall s a. Has Log s => GitHubEnv -> Request a -> Eff s GitHubError a
requestWithBackoff { octokit, githubApiUrl } githubRequest = do
  let route = Octokit.printGitHubRoute githubRequest.route
  Log.debug $ "Making request to " <> route <> " with base URL " <> githubApiUrl
  result <- Iris.fromAff do
    let
      retryOptions = defaultRetry
        { retryOnFailure = \attempt err -> case err of
            UnexpectedError _ -> false
            DecodeError _ -> false
            -- https://docs.github.com/en/rest/overview/resources-in-the-rest-api?apiVersion=2022-11-28#exceeding-the-rate-limit
            APIError { statusCode } | statusCode >= 400 && statusCode <= 500 -> false
            APIError _ -> attempt <= 3
        }
    withRetry retryOptions (Octokit.request octokit githubRequest)
  case result of
    Cancelled -> Eff.fail $ APIError { statusCode: 400, message: "Unable to reach GitHub servers." }
    Failed err -> do
      Log.debug $ "Request failed with error: " <> Octokit.printGitHubError err
      Eff.fail err
    Succeeded success -> pure success

type RequestResult =
  { modified :: DateTime
  , etag :: Maybe String
  , response :: JSON
  }

requestResultCodec :: CJ.Codec RequestResult
requestResultCodec = CJ.named "RequestResult" $ CJ.Record.object
  { etag: CJ.Common.maybe CJ.string
  , modified: Internal.Codec.iso8601DateTime
  , response: CJ.json
  }
