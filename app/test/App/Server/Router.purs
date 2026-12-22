module Test.Registry.App.Server.Router (spec) where

import Registry.App.Prelude

import Data.String as String
import Dodo as Dodo
import Effect.Exception as Exception
import Effect.Ref as Ref
import Foreign.Object as Object
import HTTPurple (Method(..), Response)
import HTTPurple.Headers as Headers
import HTTPurple.Version as Version
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment ((&))
import Iris.Effect.Fiber (Exit(..))
import Node.Process as Process
import Registry.API.V1 (Route(..))
import Registry.API.V1 as V1
import Registry.App.API as API
import Registry.App.Effect.Db as Db
import Registry.App.Effect.Log (Log(..))
import Registry.App.Iris.Aff as Iris
import Registry.App.SQLite as SQLite
import Registry.App.Server.Router as Router
import Registry.Operation as Operation
import Registry.SSH as SSH
import Registry.Test.Assert as Assert
import Registry.Test.Utils as Utils
import Test.Registry.App.SQLite (withDatabaseAff)
import Test.Spec as Spec

request :: Method -> Route -> String -> Router.Handler Response
request method route text = do
  -- HTTPurple reads the cached string rather than consuming the stream.
  string <- Eff.liftEffect $ Ref.new (Just text)
  buffer <- Eff.liftEffect $ Ref.new Nothing
  Router.router (API.getPacchettiBotti "unused")
    { method
    , route
    , body: { string, buffer, stream: Process.stdin }
    , path: []
    , query: Object.empty
    , headers: Headers.mkRequestHeaders []
    , httpVersion: Version.HTTP1_1
    , url: ""
    }

spec :: Spec.Spec Unit
spec = do
  Spec.it "returns the JSON or field error to the client with status 400" $ withDatabaseAff \db -> do
    for_ [ Tuple "{" "JSON:", Tuple """{"name":"test","ref":"v1","version":"invalid"}""" "version" ] \(Tuple text reason) -> do
      result <- Iris.toAff $ Eff.provide (Db.live db & (mempty :: Log)) $ Router.runHandler (request Post Publish text)
      case result of
        Left { status: 400, body } -> body `Assert.shouldSatisfy` String.contains (String.Pattern reason)
        _ -> Assert.fail "Expected the publish request to fail with HTTP 400"

  Spec.it "allows a failed unpublish to retry but reuses active and successful jobs" $ withDatabaseAff \db -> do
    let
      body = """{"payload":"{\"name\":\"test\",\"version\":\"1.0.0\",\"reason\":\"test\"}","signature":"ab"}"""
      submit = map (map _.status) $ Iris.toAff $ Eff.provide (Db.live db & (mempty :: Log)) $ Router.runHandler (request Post Unpublish body)
      next = liftEffect (SQLite.selectNextUnpublishJob db) >>= case _ of
        Right (Just job) -> pure job.jobId
        _ -> liftEffect $ Exception.throw "Expected a pending unpublish"
      finish jobId success = liftEffect do
        finishedAt <- nowUTC
        SQLite.finishJob db { jobId, finishedAt, success, disposition: Nothing, error: Nothing }
    submit >>= Assert.shouldEqual (Right 201)
    first <- next
    submit >>= Assert.shouldEqual (Right 200)
    finish first false
    submit >>= Assert.shouldEqual (Right 201)
    retry <- next
    retry `Assert.shouldSatisfy` (_ /= first)
    finish retry true
    submit >>= Assert.shouldEqual (Right 200)
    liftEffect (SQLite.selectJob db { jobId: first, level: Nothing, since: bottom, until: top, order: V1.ASC }) >>= \result ->
      map (map (V1.jobInfo >>> _.success)) result.job `Assert.shouldEqual` Right (Just false)

  Spec.it "logs corrupt stored payloads but does not return them on duplicate checks or job lookup" $ withDatabaseAff \db -> do
    errors <- liftEffect $ Ref.new []
    let
      logger = Log \level doc -> when (level == V1.Error) $ Eff.liftEffect $
        Ref.modify_ (_ <> [ Dodo.print Dodo.plainText Dodo.twoSpaces doc ]) errors
      payload = { name: Utils.unsafePackageName "test", newLocation: GitHub { owner: "org", repo: "test", subdir: Nothing } }
      signature = SSH.Signature "test"
      body = stringifyJson Operation.authenticatedCodec
        { payload: Operation.Transfer payload, rawPayload: stringifyJson Operation.transferCodec payload, signature }
      run handler = map (map _.status) $ Iris.toAff $ Eff.provide (Db.live db & logger) $ Router.runHandler handler
      job id = request Get (Job id { level: Nothing, since: Nothing, until: Nothing, order: Nothing }) ""
      internal = Left { status: 500, body: "Internal server error" }
    run (job (V1.JobId "missing")) >>= Assert.shouldEqual (Left { status: 404, body: "" })
    jobId <- liftEffect $ SQLite.insertTransferJob db { payload, rawPayload: "{}", signature }
    run (request Post Transfer body) >>= Assert.shouldEqual internal
    run (job jobId) >>= Assert.shouldEqual internal
    run (Eff.liftEffect (Exception.throw "database defect")) >>= Assert.shouldEqual internal
    liftEffect (SQLite.selectTransferJob db payload.name) >>= case _ of
      Right _ -> Assert.fail "Expected an unreadable transfer job"
      Left reason -> do
        let message = "Request failed: " <> reason
        liftEffect (Ref.read errors) >>= Assert.shouldEqual [ message, message, "Request failed: database defect" ]

  Spec.it "propagates cancellation instead of reporting an internal error" $ withDatabaseAff \db -> do
    result <- Iris.toAff $ Eff.provide (Db.live db & (mempty :: Log)) $ Eff.supervise do
      worker <- Eff.fork $ Router.runHandler (Eff.fromExit Cancelled)
      Eff.await worker
    case result of
      Right Cancelled -> pure unit
      _ -> Assert.fail "Expected request cancellation"
