-- | A thin client that proxies GitHub issue operations to the registry API server.
-- |
-- | When a GitHub issue is created or commented on in the purescript/registry repo,
-- | this module:
-- | 1. Parses the issue body to determine the operation type
-- | 2. Re-signs authenticated operations with pacchettibotti keys if submitted by a trustee
-- | 3. POSTs the operation to the registry API server
-- | 4. Polls for job completion, posting logs as GitHub comments
-- | 5. Closes the issue on success
module Registry.App.GitHubIssue where

import Registry.App.Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Array as Array
import Data.Codec.JSON as CJ
import Data.DateTime (DateTime)
import Data.Int as Int
import Data.String as String
import Data.Time.Duration (Milliseconds(..))
import Effect.Class.Console as Console
import Effect.Exception as Exception
import Iris.Effect (class Has, type (&), None)
import Iris.Effect.Assembly as Assembly
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Time as Time
import JSON as JSON
import JSON.Object as CJ.Object
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.API.V1 as V1
import Registry.App.API as API
import Registry.App.Auth as Auth
import Registry.App.CLI as CLI
import Registry.App.Effect.Env as Env
import Registry.App.Effect.GitHub (GitHub)
import Registry.App.Effect.GitHub as GitHub
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Retry as Retry
import Registry.App.JobClient as JobClient
import Registry.Constants as Constants
import Registry.Foreign.JsonRepair as JsonRepair
import Registry.Foreign.Octokit (GitHubError, IssueNumber(..), Octokit)
import Registry.Foreign.Octokit as Octokit
import Registry.Operation (AuthenticatedData, PackageOperation(..), PackageSetOperation(..))
import Registry.Operation as Operation

main :: Effect Unit
main = CLI.run do
  event <- initializeGitHub
  for_ event \env -> Eff.catch (void $ runGitHubIssue env) \err -> do
    let issue = issueActions env.octokit env.issue
    void $ Eff.attempt $ issue.comment ("❌ " <> err)
    Eff.fail err

type IssueActions =
  { comment :: String -> Eff None GitHubError Unit
  , close :: Eff None GitHubError Unit
  }

issueActions :: Octokit -> IssueNumber -> IssueActions
issueActions octokit issue = do
  let
    address = Constants.registry
    write request = do
      result <- Retry.timeout 30_000 $ Iris.fromAff (Octokit.requestPage octokit request 1)
      case result of
        Nothing -> Eff.fail $ Octokit.RequestTimeout (Octokit.printGitHubRoute request.route)
        Just value -> either Eff.fail (pure <<< _.value) value
  { comment: \body -> write $ Octokit.createCommentRequest { address, issue, body }
  , close: write $ Octokit.closeIssueRequest { address, issue }
  }

-- Reporting is best-effort and never counts as a failed status poll.
report :: forall s e. Has Log s => Eff None GitHubError Unit -> Eff s e Unit
report action = Eff.catch (Eff.expand action) \err ->
  Log.warn $ "Failed to update GitHub issue: " <> Octokit.printGitHubError err

runGitHubIssue :: GitHubEventEnv -> Eff None String Boolean
runGitHubIssue env = do
  let cache = Path.concat [ scratchDir, ".cache" ]
  ref <- Eff.liftEffect GitHub.newCacheRef

  let
    services = Assembly.closed Assembly.do
      Assembly.provide (Log.terminal env.logVerbosity)
      Assembly.service (GitHub.live { octokit: env.octokit, cache, ref, githubApiUrl: env.resourceEnv.githubApiUrl })
    signer = { username: env.username, privateKey: env.privateKey }
    issue = issueActions env.octokit env.issue
    registryApiUrl = env.resourceEnv.registryApiUrl

  Assembly.run services do
    submission <- case env.operation of
      Left packageSetOp@(PackageSetUpdate payload) ->
        JobClient.PackageSetUpdate <$> signPackageSetIfTrustee signer packageSetOp payload
      Right (Publish payload) -> pure $ JobClient.Publish payload
      Right (Authenticated auth) ->
        JobClient.Authenticated <$> signPacchettiBottiIfTrustee signer auth

    { jobId, disposition } <- Eff.mapError (append "Failed to submit job: " <<< JobClient.printError) $
      JobClient.submitJob registryApiUrl submission
    let
      jobIdStr = unwrap jobId
      logsUrl = Constants.dashboardUrl <> "/#/jobs/" <> jobIdStr
      details = "`" <> jobIdStr <> "`\nLogs: " <> logsUrl
      duplicate = do
        Log.debug $ "Duplicate job: " <> jobIdStr
        report $ issue.comment ("Duplicate job: " <> details)
        pure false
    case disposition of
      JobClient.CreatedJob -> do
        Log.debug $ "Job created: " <> jobIdStr
        report $ issue.comment ("Job started: " <> details)
        pollAndReport issue env.pollConfig (JobClient.fetchJob registryApiUrl jobId)
      JobClient.DuplicateActive -> duplicate
      JobClient.AlreadyPublished -> duplicate
      JobClient.LegacyDuplicate -> duplicate

-- | Poll a job until it completes, posting logs as GitHub comments.
-- | Returns true if the job succeeded, false otherwise.
pollAndReport
  :: forall s e
   . Has Log s
  => IssueActions
  -> PollConfig
  -> (Maybe DateTime -> Eff s JobClient.ClientError V1.Job)
  -> Eff s e Boolean
pollAndReport issue pollConfig fetchJob = go Nothing 0
  where
  maxConsecutiveErrors :: Int
  maxConsecutiveErrors = 5

  go :: Maybe DateTime -> Int -> Eff s e Boolean
  go lastTimestamp consecutiveErrors
    | consecutiveErrors >= maxConsecutiveErrors = do
        report $ issue.comment $ "❌ Failed to poll job status after " <> show maxConsecutiveErrors <> " consecutive errors"
        pure false
    | otherwise = do
        Time.sleep (Int.floor $ unwrap pollConfig.interval)
        Eff.attempt (fetchJob lastTimestamp) >>= case _ of
          Left err -> do
            Log.error $ "Error polling job: " <> JobClient.printError err
            go lastTimestamp (consecutiveErrors + 1)
          Right job -> do
            let info = V1.jobInfo job

            -- Post any new logs (filtered to Notice level and above, and after lastTimestamp)
            let
              newLogs = Array.filter isNewLog info.logs
              isNewLog l = l.level >= V1.Notice && case lastTimestamp of
                Nothing -> true
                Just ts -> l.timestamp > ts
            unless (Array.null newLogs) do
              let
                formatLog l = "[" <> V1.printLogLevel l.level <> "] " <> l.message
                logText = String.joinWith "\n" $ map formatLog newLogs
              report $ issue.comment $ "```\n" <> logText <> "\n```"

            -- Check if job is done
            case info.finishedAt of
              Just _ -> do
                let statusMsg = if info.success then "✅ Job completed successfully" else "❌ Job failed"
                report $ issue.comment statusMsg
                -- Close the issue on success, leave open on failure
                when info.success $ report issue.close
                pure info.success
              Nothing -> do
                -- Continue polling with updated timestamp, reset consecutive errors on success
                let newTimestamp = Array.last newLogs <#> _.timestamp
                go (newTimestamp <|> lastTimestamp) 0

-- | Configuration for polling job status
type PollConfig =
  { interval :: Milliseconds
  }

-- | Poll every five seconds until the server reports job completion.
defaultPollConfig :: PollConfig
defaultPollConfig =
  { interval: Milliseconds 5_000.0
  }

type GitHubEventEnv =
  { octokit :: Octokit
  , issue :: IssueNumber
  , username :: String
  , operation :: Either PackageSetOperation PackageOperation
  , privateKey :: String
  , resourceEnv :: Env.ResourceEnv
  , pollConfig :: PollConfig
  , logVerbosity :: LogVerbosity
  }

initializeGitHub :: Eff None String (Maybe GitHubEventEnv)
initializeGitHub = do
  token <- Eff.liftEffect $ Env.lookupRequired Env.pacchettibottiToken
  privateKey <- Eff.liftEffect $ Env.lookupRequired Env.pacchettibottiED25519
  resourceEnv <- Eff.liftEffect Env.lookupResourceEnv
  eventPath <- Eff.liftEffect $ Env.lookupRequired Env.githubEventPath

  octokit <- Eff.liftEffect $ Octokit.newOctokit token resourceEnv.githubApiUrl

  readOperation eventPath >>= case _ of
    NotJson ->
      pure Nothing

    DecodedOperation _ "pacchettibotti" _ -> do
      Eff.liftEffect $ Console.log "Skipping operation from pacchettibotti to avoid feedback loops."
      pure Nothing

    MalformedJson _ "pacchettibotti" _ -> do
      Eff.liftEffect $ Console.log "Skipping malformed JSON from pacchettibotti to avoid feedback loops."
      pure Nothing

    MalformedJson issue _ err -> do
      let
        comment = String.joinWith "\n"
          [ "The JSON input for this package update is malformed:"
          , "```"
          , err
          , "```"
          , "You can try again by commenting on this issue with a corrected payload."
          ]

      let actions = issueActions octokit issue
      Eff.mapError Octokit.printGitHubError (actions.comment comment) $> Nothing

    DecodedOperation issue username operation -> do
      pure $ Just
        { octokit
        , issue
        , username
        , operation
        , privateKey
        , resourceEnv
        , pollConfig: defaultPollConfig
        , logVerbosity: Verbose
        }

data OperationDecoding
  = NotJson
  | MalformedJson IssueNumber String String
  | DecodedOperation IssueNumber String (Either PackageSetOperation PackageOperation)

derive instance Eq OperationDecoding

readOperation :: FilePath -> Eff None String OperationDecoding
readOperation eventPath = do
  fileContents <- Eff.mapError Exception.message $ Iris.tryAff $ FS.Aff.readTextFile UTF8 eventPath

  IssueEvent { issueNumber, body, username } <- case JSON.parse fileContents >>= decodeIssueEvent of
    Left err ->
      -- If we don't receive a valid event path or the contents can't be decoded
      -- then this is a catastrophic error and we exit the workflow.
      Eff.fail $ "Error while parsing json from " <> eventPath <> " : " <> err
    Right event ->
      pure event

  let
    decodeOperation :: JSON -> Either CJ.DecodeError (Either PackageSetOperation PackageOperation)
    decodeOperation json = do
      object <- CJ.decode CJ.jobject json
      let keys = CJ.Object.keys object
      let hasKeys = all (flip Array.elem keys)
      if hasKeys [ "packages" ] then
        map (Left <<< PackageSetUpdate) (CJ.decode Operation.packageSetUpdateCodec json)
      else if hasKeys [ "name", "ref", "version" ] then
        map (Right <<< Publish) (CJ.decode Operation.publishCodec json)
      else if hasKeys [ "payload", "signature" ] then
        map (Right <<< Authenticated) (CJ.decode Operation.authenticatedCodec json)
      else
        Left $ CJ.DecodeError.basic $ String.joinWith "\n"
          [ "Could not match JSON keys to a registry operation."
          , ""
          , "Received keys: " <> String.joinWith ", " keys
          , ""
          , "Expected one of:"
          , "  - Package set update: { packages, compiler? }"
          , "  - Publish: { name, ref, compiler?, version, location?, resolutions? }"
          , "  - Authenticated (unpublish/transfer): { payload, signature }"
          ]

  case JSON.parse (JsonRepair.tryRepair (firstObject body)) of
    Left err -> Eff.liftEffect do
      Console.log "Not JSON."
      Console.logShow { err, body }
      pure NotJson
    Right json -> case decodeOperation json of
      Left jsonError -> Eff.liftEffect do
        let printedError = CJ.DecodeError.print jsonError
        Console.log $ "Malformed JSON:\n" <> printedError
        Console.log $ "Received body:\n" <> body
        pure $ MalformedJson issueNumber username printedError
      Right operation ->
        pure $ DecodedOperation issueNumber username operation

-- | Users may submit issues with contents wrapped in code fences, perhaps with
-- | a language specifier, trailing lines, and other issues. This rudimentary
-- | cleanup pass retrieves all contents within an opening { and closing }
-- | delimiter.
firstObject :: String -> String
firstObject input = fromMaybe input do
  before <- String.indexOf (String.Pattern "{") input
  let start = String.drop before input
  after <- String.lastIndexOf (String.Pattern "}") start
  pure (String.take (after + 1) start)

-- | An event triggered by a GitHub workflow, specifically via an issue comment
-- | or issue creation.
-- | https://docs.github.com/developers/webhooks-and-events/webhooks/webhook-events-and-payloads#issue_comment
newtype IssueEvent = IssueEvent
  { issueNumber :: IssueNumber
  , body :: String
  , username :: String
  }

derive instance Newtype IssueEvent _

decodeIssueEvent :: JSON -> Either String IssueEvent
decodeIssueEvent json = lmap CJ.DecodeError.print do
  object <- CJ.decode CJ.jobject json
  username <- Octokit.atKey "login" CJ.string =<< Octokit.atKey "sender" CJ.jobject object

  issueObject <- Octokit.atKey "issue" CJ.jobject object
  issueNumber <- Octokit.atKey "number" CJ.int issueObject

  -- We accept issue creation and issue comment events, but both contain an
  -- 'issue' field. However, only comments contain a 'comment' field. For that
  -- reason we first try to parse the comment and fall back to the issue if
  -- that fails.
  body <- Octokit.atKey "body" CJ.string =<< Octokit.atKey "comment" CJ.jobject object <|> pure issueObject
  pure $ IssueEvent { body, username, issueNumber: IssueNumber issueNumber }

-- | Re-sign a payload as pacchettibotti if the authenticated operation was
-- | submitted by a registry trustee.
--
-- @pacchettibotti is considered an 'owner' of all packages for authenticated
-- operations. Registry trustees can ask pacchettibotti to perform an action on
-- behalf of a package by submitting a payload with an empty signature. If the
-- payload was submitted by a trustee (ie. a member of the packaging team) then
-- pacchettibotti will re-sign it and add itself as an owner before continuing
-- with the authenticated operation.
signPacchettiBottiIfTrustee
  :: forall s
   . Has (GitHub & Log) s
  => { username :: String, privateKey :: String }
  -> AuthenticatedData
  -> Eff s String AuthenticatedData
signPacchettiBottiIfTrustee { username, privateKey } auth = do
  Eff.attempt (GitHub.listTeamMembers API.packagingTeam) >>= case _ of
    Left githubError -> do
      Log.warn $ Array.fold
        [ "Unable to fetch members of packaging team, not verifying whether requestor is a member of @purescript/packaging: "
        , Octokit.printGitHubError githubError
        ]
      pure auth
    Right members -> do
      if Array.elem username members then do
        Log.info "Authenticated payload submitted by a registry trustee, re-signing with pacchettibotti keys."
        signature <- case Auth.signPayload { privateKey, rawPayload: auth.rawPayload } of
          Left _ -> Eff.fail "Error signing transfer. cc: @purescript/packaging"
          Right signature -> pure signature
        pure $ auth { signature = signature }
      else do
        Log.info "Authenticated payload not submitted by a registry trustee, continuing with original signature."
        pure auth

-- | Sign a package set update with pacchettibotti's key if the submitter is a trustee.
-- | Non-trustees get an unsigned request (signature = Nothing).
signPackageSetIfTrustee
  :: forall s
   . Has (GitHub & Log) s
  => { username :: String, privateKey :: String }
  -> PackageSetOperation
  -> Operation.PackageSetUpdateData
  -> Eff s String Operation.PackageSetUpdateRequest
signPackageSetIfTrustee { username, privateKey } packageSetOp payload = do
  let rawPayload = JSON.print $ CJ.encode Operation.packageSetUpdateCodec payload
  Eff.attempt (GitHub.listTeamMembers API.packagingTeam) >>= case _ of
    Left githubError -> do
      Log.warn $ Array.fold
        [ "Unable to fetch members of packaging team, not signing package set request: "
        , Octokit.printGitHubError githubError
        ]
      pure { payload: packageSetOp, rawPayload, signature: Nothing }
    Right members -> do
      if Array.elem username members then do
        Log.info "Package set update submitted by a registry trustee, signing with pacchettibotti keys."
        signature <- case Auth.signPayload { privateKey, rawPayload } of
          Left _ -> Eff.fail "Error signing package set update. cc: @purescript/packaging"
          Right sig -> pure sig
        pure { payload: packageSetOp, rawPayload, signature: Just signature }
      else do
        Log.info "Package set update not submitted by a registry trustee, sending unsigned request."
        pure { payload: packageSetOp, rawPayload, signature: Nothing }
