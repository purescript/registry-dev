module Registry.App.Server.Router where

import Registry.App.Prelude hiding ((/))

import Codec.JSON.DecodeError as JSON.DecodeError
import Data.Codec.JSON as CJ
import Data.Date as Date
import Data.DateTime (DateTime(..))
import Data.Enum as Enum
import Effect.Exception as Exception
import HTTPurple (Method(..), Request, Response)
import HTTPurple as HTTPurple
import HTTPurple.Body as Body
import HTTPurple.Status as Status
import Iris.Effect (type (&))
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment ((&))
import Iris.Effect.Fiber (Exit(..))
import Partial.Unsafe (unsafePartial)
import Registry.API.V1 (Route(..), SortOrder(..))
import Registry.API.V1 as V1
import Registry.App.API as API
import Registry.App.Auth as Auth
import Registry.App.Effect.Db (Db)
import Registry.App.Effect.Db as Db
import Registry.App.Effect.Env as Env
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris
import Registry.App.SQLite (InsertPublishJobResult(..))
import Registry.App.Server.Env (ServerEnv)
import Registry.App.Server.Env as Server
import Registry.Operation (PackageSetOperation(..))
import Registry.Operation as Operation

-- | The earliest date for which we have job logs (registry server launch date)
registryLaunch :: DateTime
registryLaunch = DateTime date bottom
  where
  date = Date.canonicalDate (unsafePartial fromJust $ Enum.toEnum 2026) Date.January (unsafePartial fromJust $ Enum.toEnum 31)

runRouter :: ServerEnv -> HTTPurple.ServerM
runRouter env = do
  -- Read port from SERVER_PORT env var (optional, HTTPurple defaults to 8080)
  port <- liftEffect $ Env.lookupOptional Env.serverPort
  HTTPurple.serve
    { hostname: "0.0.0.0"
    , port
    , closingHandler: HTTPurple.NoClosingHandler
    }
    { route: V1.routes
    , router: corsMiddleware runServer
    }
  where
  runServer :: Request Route -> Aff Response
  runServer request = do
    logger <- liftEffect $ Server.logger env Nothing
    result <- Iris.toAff $ Eff.provide (Db.live env.db & logger) $
      runHandler (router (API.getPacchettiBotti env.vars.publicKey) request)
    case result of
      Left { status, body } -> HTTPurple.response status body
      Right response -> pure response

-- | CORS middleware that wraps the router.
-- | - OPTIONS requests return a 204 preflight response
-- | - All other responses have CORS headers appended
corsMiddleware :: (Request Route -> Aff Response) -> Request Route -> Aff Response
corsMiddleware next request = case request.method of
  Options ->
    HTTPurple.emptyResponse' Status.noContent preflightHeaders
  _ -> do
    response <- next request
    pure $ response { headers = response.headers <> corsHeaders }
  where
  corsHeaders =
    HTTPurple.header "Access-Control-Allow-Origin" "*"
      <> HTTPurple.header "Access-Control-Allow-Methods" "GET, HEAD, POST, OPTIONS"
      <> HTTPurple.header "Vary" "Origin"

  preflightHeaders =
    corsHeaders
      <> HTTPurple.header "Access-Control-Allow-Headers" "Content-Type"
      <> HTTPurple.header "Access-Control-Max-Age" "86400"

data RequestError
  = InvalidBody CJ.DecodeError
  | BadRequest String
  | NotFound
  | InternalError String

type Handler a = Eff (Db & Log) RequestError a

-- Observe defects before crossing into Aff, where cancellation is also an exception.
runHandler :: Handler Response -> Eff (Db & Log) { status :: Int, body :: String } Response
runHandler handler = Eff.supervise do
  worker <- Eff.fork handler
  Eff.await worker >>= case _ of
    Succeeded response -> pure response
    Failed (InvalidBody error) -> Eff.fail { status: Status.badRequest, body: JSON.DecodeError.print error }
    Failed (BadRequest body) -> Eff.fail { status: Status.badRequest, body }
    Failed NotFound -> Eff.fail { status: Status.notFound, body: "" }
    Failed (InternalError message) -> internalError message
    Died error -> internalError (Exception.message error)
    Cancelled -> Eff.fromExit Cancelled
  where
  internalError message = do
    Log.error $ "Request failed: " <> message
    Eff.fail { status: Status.internalServerError, body: "Internal server error" }

jsonOk :: forall a. CJ.Codec a -> a -> Handler Response
jsonOk codec datum = Iris.fromAff $ HTTPurple.ok' HTTPurple.jsonHeaders $ stringifyJson codec datum

jsonCreated :: forall a. CJ.Codec a -> a -> Handler Response
jsonCreated codec datum = Iris.fromAff $ HTTPurple.response' Status.created HTTPurple.jsonHeaders $ stringifyJson codec datum

router :: Owner -> Request Route -> Handler Response
router pacchettiBotti { route, method, body } = case route, method of
  Publish, Post -> do
    publish <- decode Operation.publishCodec
    Log.info $ "Received Publish request: " <> printJson Operation.publishCodec publish

    Db.insertPublishJob { payload: publish } >>= case _ of
      PublishJobCreated jobId ->
        jsonCreated V1.publishJobResponseCodec { jobId, disposition: Just V1.Created }
      PublishJobDuplicateActive jobId -> do
        Log.warn $ "Duplicate active publish job, returning existing one: " <> unwrap jobId
        jsonOk V1.publishJobResponseCodec { jobId, disposition: Just V1.DuplicateActive }
      PublishJobAlreadyPublished jobId -> do
        Log.info $ "Equivalent publish job already succeeded, returning existing one: " <> unwrap jobId
        jsonOk V1.publishJobResponseCodec { jobId, disposition: Just V1.AlreadyPublishedSubmission }

  Unpublish, Post -> do
    auth <- decode Operation.authenticatedCodec
    case auth.payload of
      Operation.Unpublish payload -> do
        Log.info $ "Received Unpublish request: " <> printJson Operation.unpublishCodec payload

        Eff.mapError InternalError (Db.selectUnpublishJob payload.name payload.version) >>= case _ of
          Just job -> do
            Log.warn $ "Duplicate unpublish job insertion, returning existing one: " <> unwrap job.jobId
            jsonOk V1.jobCreatedResponseCodec { jobId: job.jobId }
          Nothing -> do
            jobId <- Db.insertUnpublishJob
              { payload: payload
              , rawPayload: auth.rawPayload
              , signature: auth.signature
              }
            jsonCreated V1.jobCreatedResponseCodec { jobId }
      _ ->
        Eff.fail $ BadRequest "Expected unpublish operation."

  Transfer, Post -> do
    auth <- decode Operation.authenticatedCodec
    case auth.payload of
      Operation.Transfer payload -> do
        Log.info $ "Received Transfer request: " <> printJson Operation.transferCodec payload

        Eff.mapError InternalError (Db.selectTransferJob payload.name) >>= case _ of
          Just job -> do
            Log.warn $ "Duplicate transfer job insertion, returning existing one: " <> unwrap job.jobId
            jsonOk V1.jobCreatedResponseCodec { jobId: job.jobId }
          Nothing -> do
            jobId <- Db.insertTransferJob
              { payload: payload
              , rawPayload: auth.rawPayload
              , signature: auth.signature
              }
            jsonCreated V1.jobCreatedResponseCodec { jobId }
      _ ->
        Eff.fail $ BadRequest "Expected transfer operation."

  Jobs { since: since', until: until', order: order', include_completed }, Get -> do
    now <- Eff.liftEffect nowUTC
    let since = fromMaybe registryLaunch since'
    let until = fromMaybe now until'
    let order = fromMaybe ASC order'
    jobs <- Db.selectJobs { includeCompleted: fromMaybe false include_completed, since, until, order }
    jsonOk (CJ.array V1.jobCodec) jobs

  Job jobId { level: maybeLogLevel, since: since', until: until', order: order' }, Get -> do
    now <- Eff.liftEffect nowUTC
    let since = fromMaybe registryLaunch since'
    let until = fromMaybe now until'
    let order = fromMaybe ASC order'
    Eff.mapError InternalError (Db.selectJob { jobId, level: maybeLogLevel, since, until, order }) >>= case _ of
      Nothing -> Eff.fail NotFound
      Just job -> jsonOk V1.jobCodec job

  PackageSets, Post -> do
    request <- decode Operation.packageSetUpdateRequestCodec
    Log.info $ "Received PackageSet request: " <> request.rawPayload

    -- Check if the operation requires authentication (compiler change or package removal)
    let
      PackageSetUpdate payload = request.payload
      didChangeCompiler = isJust payload.compiler
      didRemovePackages = any isNothing payload.packages
      requiresAuth = didChangeCompiler || didRemovePackages

    -- If restricted operation, verify pacchettibotti signature
    when requiresAuth do
      authResult <- Iris.fromAff $ Auth.verifyPackageSetPayload pacchettiBotti request
      either (Eff.fail <<< BadRequest) pure authResult
      Log.info "Package set authentication successful."

    -- Check for duplicate pending job with the same payload
    Eff.mapError InternalError (Db.selectPackageSetJobByPayload request.payload) >>= case _ of
      Just job -> do
        Log.warn $ "Duplicate package set job insertion, returning existing one: " <> unwrap job.jobId
        jsonOk V1.jobCreatedResponseCodec { jobId: job.jobId }
      Nothing -> do
        jobId <- Db.insertPackageSetJob
          { payload: request.payload
          , rawPayload: request.rawPayload
          , signature: request.signature
          }
        jsonCreated V1.jobCreatedResponseCodec { jobId }

  Status, Get ->
    Iris.fromAff $ HTTPurple.emptyResponse Status.ok

  Status, Head ->
    Iris.fromAff $ HTTPurple.emptyResponse Status.ok

  _, _ ->
    Eff.fail NotFound
  where
  decode :: forall a. CJ.Codec a -> Handler a
  decode codec = do
    text <- Iris.fromAff (Body.toString body)
    either (Eff.fail <<< InvalidBody) pure (parseJson codec text)
