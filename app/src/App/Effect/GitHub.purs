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
import Data.Array as Array
import Data.Codec.JSON as CJ
import Data.Codec.JSON.Record as CJ.Record
import Data.DateTime (DateTime)
import Data.DateTime as DateTime
import Data.Time.Duration as Duration
import Iris.Effect (class Has, None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import JSON as JSON
import Registry.App.Effect.Cache (class CacheKey, class FsEncodable, Cache)
import Registry.App.Effect.Cache as Cache
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Retry as Retry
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

type RequestResult = { modified :: DateTime, response :: JSON }

data RequestKey = RequestKey URL GitHubRoute
newtype CacheRef = CacheRef (Cache RequestKey RequestResult)

instance CacheKey RequestKey RequestResult where
  keyId (RequestKey base route) = "Request__" <> base <> " " <> Octokit.printGitHubRoute route

instance FsEncodable RequestKey RequestResult where
  encoding _ = Cache.json $ CJ.named "RequestResult" $ CJ.Record.object
    { modified: Internal.Codec.iso8601DateTime
    , response: CJ.json
    }

newCacheRef :: forall m. MonadEffect m => m CacheRef
newCacheRef = CacheRef <$> Cache.memory

type GitHubEnv =
  { ref :: CacheRef
  , cache :: FilePath
  , octokit :: Octokit
  , githubApiUrl :: URL
  }

live :: forall s e. Has Log s => GitHubEnv -> Eff s e GitHub
live env@{ ref: CacheRef memory } = do
  cache <- Cache.layered memory <$> Cache.fs env.cache
  services <- Eff.capture @Log
  pure $ GitHub
    { listTags: \address -> Eff.provide services do
        Log.debug $ "Listing tags for " <> address.owner <> "/" <> address.repo
        cached cache env.githubApiUrl (list env) (Octokit.listTagsRequest address)
    , listCommitsSince: \address since -> Eff.provide services do
        Log.debug $ "Listing commits since " <> Internal.Codec.formatIso8601 since <> " for " <> address.owner <> "/" <> address.repo
        map _.sha <$> cached cache env.githubApiUrl (list env) (Octokit.listCommitsSinceRequest { address, since })
    , listTeamMembers: \team -> Eff.provide services do
        Log.debug $ "Listing members of team " <> team.org <> "/" <> team.team
        map _.login <$> list env (Octokit.listTeamMembersRequest team)
    , getContent: \address (RawVersion ref) path -> Eff.provide services do
        Log.debug $ "Fetching content from " <> address.owner <> "/" <> address.repo <> " at ref " <> ref <> " at path " <> path
        result <- cached cache env.githubApiUrl (get env) (Octokit.getContentRequest { address, ref, path })
        case Octokit.decodeBase64Content result of
          Left base64Error -> do
            Log.debug $ "Failed to decode base64-encoded file: " <> base64Error
            Eff.fail $ DecodeError base64Error
          Right decoded -> pure decoded
    , getRefCommit: \address (RawVersion ref) -> Eff.provide services do
        Log.debug $ "Fetching commit associated with ref " <> ref <> " on repository " <> address.owner <> "/" <> address.repo
        cached cache env.githubApiUrl (get env) (Octokit.getRefCommitRequest { address, ref })
    , getCommitDate: \address commitSha -> Eff.provide services do
        Log.debug $ "Fetching commit date associated with commit sha " <> commitSha <> " on repository " <> address.owner <> "/" <> address.repo
        cached cache env.githubApiUrl (get env) (Octokit.getCommitDateRequest { address, commitSha })
    }

-- Only successful reads are reusable. Team membership authorizes writes and
-- always goes directly to GitHub.
cached :: forall s a. Cache RequestKey RequestResult -> URL -> (Request a -> Eff s GitHubError a) -> Request a -> Eff s GitHubError a
cached cache githubApiUrl fetch req = do
  now <- Eff.liftEffect nowUTC
  let
    key = RequestKey githubApiUrl req.route
    refresh = do
      value <- fetch req
      Cache.put cache key { modified: now, response: CJ.encode req.codec value }
      pure value
  Cache.get cache key >>= case _ of
    Just entry | DateTime.diff now entry.modified < Duration.Hours 23.0 ->
      case CJ.decode req.codec entry.response of
        Right value -> pure value
        Left _ -> Cache.delete cache key *> refresh
    _ -> refresh

get :: forall s a. GitHubEnv -> Request a -> Eff s GitHubError a
get env req = _.value <$> readPage env req 1

list :: forall s a. GitHubEnv -> Request (Array a) -> Eff s GitHubError (Array a)
list env req = do
  result <- Retry.timeout 60_000 (go 1 [])
  maybe (Eff.fail $ RequestTimeout $ Octokit.printGitHubRoute req.route) pure result
  where
  go number pages = do
    { value, more } <- readPage env req number
    let allPages = Array.snoc pages value
    if more then go (number + 1) allPages else pure (Array.concat allPages)

readPage :: forall s a. GitHubEnv -> Request a -> Int -> Eff s GitHubError { value :: a, more :: Boolean }
readPage { octokit } req number = Eff.mapError describe $ Retry.run (Duration.Milliseconds 5_000.0) retryable do
  Iris.fromAff (Octokit.requestPage octokit req number) >>= either Eff.fail pure
  where
  retryable _ Retry.TimedOut = true
  retryable _ (Retry.Rejected (UnexpectedError _)) = true
  retryable _ (Retry.Rejected (APIError { statusCode })) = statusCode >= 500
  retryable _ _ = false

  describe Retry.TimedOut = RequestTimeout (Octokit.printGitHubRoute req.route <> " page " <> show number)
  describe (Retry.Rejected err) = err
