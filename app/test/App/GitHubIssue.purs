module Test.Registry.App.GitHubIssue
  ( spec
  ) where

import Registry.App.Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Array as Array
import Data.Codec.JSON as CJ
import Data.Map as Map
import Data.Time.Duration (Milliseconds(..))
import Effect.Ref as Ref
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment as Environment
import JSON as JSON
import Node.Path as Path
import Registry.API.V1 as V1
import Registry.App.Effect.Log as Log
import Registry.App.GitHubIssue as GitHubIssue
import Registry.App.Iris.Aff as Iris
import Registry.App.JobClient as JobClient
import Registry.Foreign.Octokit (IssueNumber(..))
import Registry.Foreign.Octokit as Octokit
import Registry.Operation (PackageOperation(..), PackageSetOperation(..))
import Registry.Operation as Operation
import Registry.Test.Assert as Assert
import Registry.Test.Utils as Utils
import Test.Spec (Spec)
import Test.Spec as Spec

spec :: Spec Unit
spec = do
  Spec.describe "Decodes GitHub event to Operation"
    decodeEventsToOps

  Spec.it "uses V1 status for legacy responses and preserves publish dispositions" do
    let
      decode status body = JobClient.decodeSubmission { status, body }
      jobId = V1.JobId "abc"
      legacy = """{"jobId":"abc"}"""
    decode 201 legacy `Assert.shouldEqual` Right { jobId, disposition: JobClient.CreatedJob }
    decode 200 legacy `Assert.shouldEqual` Right { jobId, disposition: JobClient.LegacyDuplicate }
    decode 201 """{"jobId":"abc","disposition":"created"}"""
      `Assert.shouldEqual` Right { jobId, disposition: JobClient.CreatedJob }
    decode 200 """{"jobId":"abc","disposition":"duplicate-active"}"""
      `Assert.shouldEqual` Right { jobId, disposition: JobClient.DuplicateActive }
    decode 200 """{"jobId":"abc","disposition":"already-published"}"""
      `Assert.shouldEqual` Right { jobId, disposition: JobClient.AlreadyPublished }
    decode 503 legacy `Assert.shouldEqual` Left (JobClient.HttpError 503 legacy)
    case decode 201 "{}" of
      Left (JobClient.DecodeError "response" _) -> pure unit
      _ -> Assert.fail "Expected a missing job ID to fail decoding"

  Spec.it "rejects publish dispositions that contradict the HTTP status" do
    for_
      [ { status: 200, body: """{"jobId":"abc","disposition":"created"}""" }
      , { status: 201, body: """{"jobId":"abc","disposition":"duplicate-active"}""" }
      , { status: 201, body: """{"jobId":"abc","disposition":"already-published"}""" }
      ]
      \response -> case JobClient.decodeSubmission response of
        Left (JobClient.DecodeError "response" _) -> pure unit
        _ -> Assert.fail $ "Expected a decoding error for " <> show response

  Spec.it "stops after five failed polls without replaying a failed status comment" do
    polls <- liftEffect $ Ref.new 0
    writes <- liftEffect $ Ref.new []
    let
      fetch _ = do
        Eff.liftEffect $ Ref.modify_ (_ + 1) polls
        Eff.fail $ JobClient.HttpError 503 "unavailable"
      issue =
        { comment: \body -> do
            Eff.liftEffect $ Ref.modify_ (flip Array.snoc body) writes
            Eff.fail $ Octokit.UnexpectedError "lost acknowledgement"
        , close: Eff.liftEffect $ Ref.modify_ (flip Array.snoc "close") writes
        }
    result <- Iris.toAff $ Eff.provide (Environment.singleton (Log.terminal Quiet)) $
      GitHubIssue.pollAndReport issue { interval: Milliseconds 0.0 } fetch
    Assert.shouldEqualRight false result
    liftEffect (Ref.read polls) >>= Assert.shouldEqual 5
    liftEffect (Ref.read writes) >>= Assert.shouldEqual [ "❌ Failed to poll job status after 5 consecutive errors" ]

decodeEventsToOps :: Spec.Spec Unit
decodeEventsToOps = do
  Spec.it "decodes an Update operation" do
    let
      issueNumber = IssueNumber 43
      username = "Codertocat"
      operation = Publish
        { name: Utils.unsafePackageName "something"
        , ref: "v1.2.3"
        , version: Utils.unsafeVersion "1.2.3"
        , compiler: Just $ Utils.unsafeVersion "0.15.0"
        , resolutions: Just $ Map.fromFoldable [ Utils.unsafePackageName "prelude" /\ Utils.unsafeVersion "1.0.0" ]
        , location: Nothing
        }

    res <- Iris.toAff $ GitHubIssue.readOperation $ Path.concat [ "app", "fixtures", "update_issue_comment.json" ]
    Assert.shouldEqualRight (GitHubIssue.DecodedOperation issueNumber username (Right operation)) res

  Spec.it "decodes an Addition operation" do
    let
      issueNumber = IssueNumber 149
      username = "Codertocat"
      operation = Publish
        { name: Utils.unsafePackageName "prelude"
        , ref: "v5.0.0"
        , version: Utils.unsafeVersion "5.0.0"
        , location: Just $ GitHub { subdir: Nothing, owner: "purescript", repo: "purescript-prelude" }
        , compiler: Just $ Utils.unsafeVersion "0.15.0"
        , resolutions: Just $ Map.fromFoldable [ Utils.unsafePackageName "prelude" /\ Utils.unsafeVersion "1.0.0" ]
        }

    res <- Iris.toAff $ GitHubIssue.readOperation $ Path.concat [ "app", "fixtures", "addition_issue_created.json" ]
    Assert.shouldEqualRight (GitHubIssue.DecodedOperation issueNumber username (Right operation)) res

  Spec.it "decodes a Package Set Update operation" do
    let
      issueNumber = IssueNumber 149
      username = "Codertocat"
      operation = PackageSetUpdate
        { compiler: Nothing
        , packages: Map.fromFoldable
            [ Utils.unsafePackageName "aff" /\ Just (Utils.unsafeVersion "7.0.0")
            , Utils.unsafePackageName "argonaut" /\ Nothing
            ]
        }

    res <- Iris.toAff $ GitHubIssue.readOperation $ Path.concat [ "app", "fixtures", "package-set-update_issue_created.json" ]
    Assert.shouldEqualRight (GitHubIssue.DecodedOperation issueNumber username (Left operation)) res

  Spec.it "decodes lenient JSON" do
    let
      operation = Publish
        { name: Utils.unsafePackageName "prelude"
        , ref: "v5.0.0"
        , version: Utils.unsafeVersion "5.0.0"
        , location: Just $ GitHub { subdir: Nothing, owner: "purescript", repo: "purescript-prelude" }
        , compiler: Just $ Utils.unsafeVersion "0.15.0"
        , resolutions: Nothing
        }

      rawOperation = preludeAdditionString

      parseJson = bimap CJ.DecodeError.print Publish <<< CJ.decode Operation.publishCodec <=< JSON.parse

    parseJson (GitHubIssue.firstObject rawOperation) `Assert.shouldEqual` (Right operation)

  Spec.it "returns a sensible error message when the JSON fails to parse" do
    let
      rawOperation = packageNameTooLongString

      parseJson = bimap CJ.DecodeError.print Publish <<< CJ.decode Operation.publishCodec <=< JSON.parse

    parseJson (GitHubIssue.firstObject rawOperation) `Assert.shouldEqual` (Left "$.name: Could not decode Publish:\n  Could not decode PackageName:\n    Package name cannot be longer than 150 characters")

preludeAdditionString :: String
preludeAdditionString =
  """
  Here's my new package!

  ```json
  {
    "name": "prelude",
    "ref": "v5.0.0",
    "version": "5.0.0",
    "location": {
      "githubOwner": "purescript",
      "githubRepo": "purescript-prelude"
    },
    "compiler": "0.15.0"
  }
  ```

  Thanks!
  """

packageNameTooLongString :: String
packageNameTooLongString =
  """
  ```
  {
    "name": "packagenamewayyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyytoolong",
    "ref": "v5.0.0",
    "version": "5.0.0",
    "location": {
      "githubOwner": "purescript",
      "githubRepo": "purescript-prelude"
    },
    "compiler": "0.15.0"
  }
  ```
  """
