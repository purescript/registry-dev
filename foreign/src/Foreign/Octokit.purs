-- | Low-level bindings to Octokit and its request functions.
-- |
-- | There is a GitHub module in the registry application as well, containing
-- | app-specific requests, but the modules are kept separate because this low-
-- | level code is required to implement both the app-specific requests and the
-- | logging effect that those requests rely on.
module Registry.Foreign.Octokit
  ( Address
  , Base64Content(..)
  , GitHubAPIError
  , GitHubError(..)
  , GitHubRoute(..)
  , GitHubToken(..)
  , IssueNumber(..)
  , Octokit
  , RateLimit
  , Request
  , Tag
  , Team
  , TeamMember
  , atKey
  , closeIssueRequest
  , createCommentRequest
  , decodeBase64Content
  , getCommitDateRequest
  , getContentRequest
  , getRefCommitRequest
  , listCommitsSinceRequest
  , listTagsRequest
  , listTeamMembersRequest
  , CommitSha
  , newOctokit
  , printGitHubError
  , printGitHubRoute
  , rateLimitRequest
  , requestPage
  ) where

import Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Control.Monad.Except (except)
import Control.Promise (Promise)
import Control.Promise as Promise
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Codec as Codec
import Data.Codec.JSON as CJ
import Data.Codec.JSON.Record as CJ.Record
import Data.DateTime (DateTime)
import Data.DateTime.Instant (Instant)
import Data.DateTime.Instant as Instant
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe)
import Data.Maybe as Maybe
import Data.Newtype (class Newtype, unwrap)
import Data.Profunctor as Profunctor
import Data.String as String
import Data.String.Base64 as Base64
import Data.Tuple (Tuple(..))
import Effect.Aff as Aff
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Uncurried (EffectFn2, EffectFn6, runEffectFn2, runEffectFn6)
import Foreign.Object (Object)
import Foreign.Object as Object
import JS.Fetch.AbortController (AbortSignal)
import JSON (JSON)
import JSON as JSON
import JSON.Object as JSON.Object
import JSON.Path as JSON.Path
import Node.Path (FilePath)
import Registry.Foreign.Abort as Abort
import Registry.Internal.Codec as Internal.Codec

-- | A private GitHub API token
newtype GitHubToken = GitHubToken String

derive instance Newtype GitHubToken _
derive newtype instance Eq GitHubToken
derive newtype instance Ord GitHubToken

-- | An instance of GitHub's Octokit client
foreign import data Octokit :: Type

foreign import newOctokitImpl :: EffectFn2 GitHubToken String Octokit

newOctokit :: forall m. MonadEffect m => GitHubToken -> String -> m Octokit
newOctokit token baseUrl = liftEffect $ runEffectFn2 newOctokitImpl token baseUrl

-- | A newline-delimited base64-encoded file retrieved from the GitHub API
newtype Base64Content = Base64Content String

derive instance Newtype Base64Content _

decodeBase64Content :: Base64Content -> Either String String
decodeBase64Content (Base64Content string) =
  -- Join base64 chunks before decoding to avoid splitting multi-byte UTF-8
  -- sequences. GitHub's API returns base64 with embedded newlines.
  case Base64.decode $ String.replaceAll (String.Pattern "\n") (String.Replacement "") string of
    Left error -> Left $ Aff.message error
    Right value -> Right value

-- | The address of a GitHub repository as a owner/repo pair.
type Address = { owner :: String, repo :: String }

-- | The numeric ID of an issue on GitHub. Should be paired with an Address to
-- | fully identify the location of the issue.
newtype IssueNumber = IssueNumber Int

instance Newtype IssueNumber Int
derive newtype instance Eq IssueNumber

-- | A team within a GitHub organization
type Team = { org :: String, team :: String }

-- | A member of a GitHub organization as a pair of their username (login) and
-- | their unique identifier.
type TeamMember = { login :: String, id :: Int }

-- | List members of the given team.
-- | https://github.com/octokit/plugin-rest-endpoint-methods.js/blob/v5.16.0/docs/teams/listMembersInOrg.md
listTeamMembersRequest :: Team -> Request (Array TeamMember)
listTeamMembersRequest team =
  { route: GitHubRoute GET [ "orgs", team.org, "teams", team.team, "members" ] Map.empty
  , headers: Object.empty
  , args: noArgs
  , paginate: true
  , codec: CJ.array $ CJ.named "TeamMember" $ CJ.Record.object { login: CJ.string, id: CJ.int }
  }

type Tag = { name :: String, sha :: String, url :: String }

-- | List repository tags
-- | https://github.com/octokit/plugin-rest-endpoint-methods.js/blob/v5.16.0/docs/repos/listTags.md
listTagsRequest :: Address -> Request (Array Tag)
listTagsRequest address =
  { route: GitHubRoute GET [ "repos", address.owner, address.repo, "tags" ] Map.empty
  , headers: Object.empty
  , args: noArgs
  , paginate: true
  , codec: CJ.array $ Profunctor.dimap toJsonRep fromJsonRep $ CJ.named "Tag" $ CJ.Record.object
      { name: CJ.string
      , commit: CJ.Record.object { sha: CJ.string, url: CJ.string }
      }
  }
  where
  toJsonRep { name, sha, url } = { name, commit: { sha, url } }
  fromJsonRep { name, commit } = { name, sha: commit.sha, url: commit.url }

type CommitSha = { sha :: String }

-- | List repository commits since a given date
-- | https://docs.github.com/en/rest/commits/commits#list-commits
listCommitsSinceRequest :: { address :: Address, since :: DateTime } -> Request (Array CommitSha)
listCommitsSinceRequest { address, since } =
  { route: GitHubRoute GET [ "repos", address.owner, address.repo, "commits" ] (Map.singleton "since" (Internal.Codec.formatIso8601 since))
  , headers: Object.empty
  , args: noArgs
  , paginate: true
  , codec: CJ.array $ CJ.named "CommitSha" $ CJ.Record.object { sha: CJ.string }
  }

-- | Fetch a specific file  from the provided repository at the given ref and
-- | filepath. Filepaths should lead to a single file from the root of the repo.
-- | https://github.com/octokit/plugin-rest-endpoint-methods.js/blob/v5.16.0/docs/repos/getContent.md
getContentRequest :: { address :: Address, ref :: String, path :: FilePath } -> Request Base64Content
getContentRequest { address, ref, path } =
  { route: GitHubRoute GET [ "repos", address.owner, address.repo, "contents", path ] (Map.singleton "ref" ref)
  , headers: Object.empty
  , args: noArgs
  , paginate: false
  , codec: Profunctor.dimap toJsonRep fromJsonRep $ CJ.named "Content" $ CJ.Record.object
      { data: CJ.Record.object
          { type: value "file"
          , encoding: value "base64"
          , content: CJ.string
          }
      }
  }
  where
  value :: String -> CJ.Codec String
  value expected = Codec.codec'
    ( \json -> except $ CJ.decode CJ.string json >>= \decoded -> case decoded == expected of
        true -> pure expected
        false -> Left (CJ.DecodeError.basic $ "Unexpected JSON value (expecting '" <> expected <> "'): " <> JSON.print json)
    )
    (\_ -> CJ.encode CJ.string expected)

  toJsonRep (Base64Content str) = { data: { type: "file", encoding: "base64", content: str } }
  fromJsonRep { data: { content } } = Base64Content content

-- | Fetch the commit SHA for a given ref on a GitHub repository
-- | https://github.com/octokit/plugin-rest-endpoint-methods.js/blob/v5.16.0/docs/git/getRef.md
getRefCommitRequest :: { address :: Address, ref :: String } -> Request String
getRefCommitRequest { address, ref } =
  { route: GitHubRoute GET [ "repos", address.owner, address.repo, "git", "ref", ref ] Map.empty
  , headers: Object.empty
  , args: noArgs
  , paginate: false
  , codec: Profunctor.dimap toJsonRep fromJsonRep $ CJ.named "Ref" $ CJ.Record.object { object: CJ.Record.object { sha: CJ.string } }
  }
  where
  toJsonRep sha = { object: { sha } }
  fromJsonRep = _.object.sha

-- | Fetch the date associated with a given commit, in the RFC3339String format.
-- | https://github.com/octokit/plugin-rest-endpoint-methods.js/blob/v5.16.0/docs/git/getCommit.md
getCommitDateRequest :: { address :: Address, commitSha :: String } -> Request DateTime
getCommitDateRequest { address, commitSha } =
  { route: GitHubRoute GET [ "repos", address.owner, address.repo, "git", "commits", commitSha ] Map.empty
  , headers: Object.empty
  , args: noArgs
  , paginate: false
  , codec: Profunctor.dimap toJsonRep fromJsonRep $ CJ.named "Commit" $ CJ.Record.object
      { committer: CJ.Record.object { date: Internal.Codec.iso8601DateTime } }
  }
  where
  toJsonRep date = { committer: { date } }
  fromJsonRep = _.committer.date

-- | Create a comment on an issue. Requires authentication.
-- | https://github.com/octokit/plugin-rest-endpoint-methods.js/blob/v5.16.0/docs/issues/createComment.md
createCommentRequest :: { address :: Address, issue :: IssueNumber, body :: String } -> Request Unit
createCommentRequest { address, issue: IssueNumber issue, body } =
  { route: GitHubRoute POST [ "repos", address.owner, address.repo, "issues", Int.toStringAs Int.decimal issue, "comments" ] Map.empty
  , headers: Object.empty
  , args: Object.singleton "body" body
  , paginate: false
  , codec: Codec.codec' (\_ -> pure unit) (CJ.encode CJ.null)
  }

-- | Close an issue. Requires authentication.
-- | https://github.com/octokit/plugin-rest-endpoint-methods.js/blob/v5.16.0/docs/issues/update.md
closeIssueRequest :: { address :: Address, issue :: IssueNumber } -> Request Unit
closeIssueRequest { address, issue: IssueNumber issue } =
  { route: GitHubRoute PATCH [ "repos", address.owner, address.repo, "issues", Int.toStringAs Int.decimal issue ] Map.empty
  , headers: Object.empty
  , args: Object.singleton "state" "closed"
  , paginate: false
  , codec: Codec.codec' (\_ -> pure unit) (CJ.encode CJ.null)
  }

type RateLimit =
  { limit :: Int
  , remaining :: Int
  , resetTime :: Maybe Instant
  }

rateLimitRequest :: Request RateLimit
rateLimitRequest =
  { route: GitHubRoute GET [ "rate_limit" ] Map.empty
  , headers: Object.empty
  , args: noArgs
  , paginate: false
  , codec: Profunctor.dimap toJsonRep fromJsonRep $ CJ.named "RateLimit" $ CJ.Record.object
      { data: CJ.Record.object
          { resources: CJ.Record.object
              { core: CJ.Record.object
                  { limit: CJ.int
                  , remaining: CJ.int
                  , reset: CJ.number
                  }
              }
          }
      }
  }
  where
  toJsonRep { limit, remaining, resetTime } = do
    let reset = Maybe.fromMaybe (-9999.0) ((unwrap <<< Instant.unInstant) <$> resetTime)
    { data: { resources: { core: { limit, remaining, reset } } } }

  fromJsonRep { data: { resources: { core: { limit, remaining, reset } } } } =
    { limit, remaining, resetTime: Instant.instant $ Aff.Milliseconds $ reset * 1000.0 }

-- | A route for the GitHub API, ie. "GET /repos/purescript/registry/tags".
-- | Meant for internal use.
data GitHubRoute = GitHubRoute Method (Array String) (Map String String)

derive instance Eq GitHubRoute
derive instance Ord GitHubRoute

-- | Format a route as a usable GitHub route for Octokit
printGitHubRoute :: GitHubRoute -> String
printGitHubRoute (GitHubRoute method segments params) = show method <> " " <> printPath <> printParams
  where
  printPath = Array.foldMap (append "/") segments
  printParams = case Map.size params of
    0 -> ""
    _ -> append "?" $ String.joinWith "&" $ map (\(Tuple key val) -> key <> "=" <> val) $ Map.toUnfoldable params

noArgs :: Object String
noArgs = Object.empty

type Request a =
  { route :: GitHubRoute
  , headers :: Object String
  , args :: Object String
  , paginate :: Boolean
  , codec :: CJ.Codec a
  }

type Page a = { value :: a, more :: Boolean }

foreign import requestImpl
  :: forall r
   . EffectFn6 Octokit String
       { headers :: Object String, args :: Object String, paginate :: Boolean, page :: Int }
       AbortSignal
       ({ statusCode :: Int, message :: String, limited :: Boolean } -> r)
       (Page JSON -> r)
       (Promise r)

requestPage :: forall a. Octokit -> Request a -> Int -> Aff.Aff (Either GitHubError (Page a))
requestPage octokit { route, headers, args, paginate, codec } page = do
  result <- Abort.withSignal \signal -> Promise.toAffE $
    runEffectFn6 requestImpl octokit (printGitHubRoute route) { headers, args, paginate, page } signal Left Right
  pure case result of
    Left { statusCode: 0, message } -> Left $ UnexpectedError message
    Left { statusCode, message, limited } -> Left $ (if limited then RateLimited else APIError) { statusCode, message }
    Right { value, more } -> do
      parsed <- lmap (DecodeError <<< CJ.DecodeError.print) $ CJ.decode codec value
      pure { value: parsed, more }

type GitHubAPIError =
  { statusCode :: Int
  , message :: String
  }

data GitHubError
  = UnexpectedError String
  | APIError GitHubAPIError
  | RateLimited GitHubAPIError
  | RequestTimeout String
  | DecodeError String

derive instance Eq GitHubError
derive instance Ord GitHubError

printGitHubError :: GitHubError -> String
printGitHubError = case _ of
  RequestTimeout route -> "GitHub request timed out: " <> route
  RateLimited err -> "GitHub rate limit (" <> show err.statusCode <> "): " <> err.message
  UnexpectedError message -> Array.fold
    [ "Unexpected error: "
    , message
    ]
  APIError fields -> Array.fold
    [ "GitHub API error ("
    , Int.toStringAs Int.decimal fields.statusCode
    , "): "
    , fields.message
    ]
  DecodeError error -> Array.fold
    [ "Decoding error: "
    , error
    ]

atKey :: forall a. String -> CJ.Codec a -> JSON.JObject -> Either CJ.DecodeError a
atKey key codec object =
  Maybe.maybe
    (Left $ CJ.DecodeError.noValueFound $ JSON.Path.AtKey key JSON.Path.Tip)
    (lmap (CJ.DecodeError.withPath (\p -> JSON.Path.extend p (JSON.Path.AtKey key JSON.Path.Tip))) <<< CJ.decode codec)
    (JSON.Object.lookup key object)
