module Registry.App.JobClient
  ( Submission(..)
  , SubmissionResult
  , ClientError(..)
  , printError
  , submitJob
  , decodeSubmission
  , fetchJob
  ) where

import Registry.App.Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Codec.JSON as CJ
import Data.DateTime (DateTime)
import Data.HTTP.Method (Method(..))
import Effect.Exception (Error)
import Effect.Exception as Exception
import Iris.Effect (class Has)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import JS.Fetch.Headers as Headers
import JS.Fetch.Request as Request
import JSON as JSON
import Registry.API.V1 as V1
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Http (Response)
import Registry.App.Http as Http
import Registry.App.Iris.Retry as Retry
import Registry.Internal.Codec as Internal.Codec
import Registry.Operation as Operation

data Submission
  = Publish Operation.PublishData
  | Authenticated Operation.AuthenticatedData
  | PackageSetUpdate Operation.PackageSetUpdateRequest

type SubmissionResult =
  { jobId :: V1.JobId
  , created :: Boolean
  , disposition :: Maybe V1.PublishSubmissionDisposition
  }

data ClientError
  = NetworkError String
  | HttpError Int String
  | DecodeError String String

derive instance Eq ClientError

printError :: ClientError -> String
printError = case _ of
  NetworkError err -> "Network error: " <> err
  HttpError status body -> "HTTP " <> show status <> ": " <> body
  DecodeError what err -> "Failed to parse " <> what <> ": " <> err

submitJob :: forall s. Has Log s => URL -> Submission -> Eff s ClientError SubmissionResult
submitJob baseUrl submission = do
  let
    { endpoint, body } = case submission of
      Publish payload ->
        { endpoint: "/v1/publish", body: CJ.encode Operation.publishCodec payload }
      Authenticated auth ->
        { endpoint: case auth.payload of
            Operation.Unpublish _ -> "/v1/unpublish"
            Operation.Transfer _ -> "/v1/transfer"
        , body: CJ.encode Operation.authenticatedCodec auth
        }
      PackageSetUpdate request ->
        { endpoint: "/v1/package-sets", body: CJ.encode Operation.packageSetUpdateRequestCodec request }
    url = baseUrl <> endpoint
  Log.debug $ "Submitting to " <> url
  let headers = Headers.fromRecord { "Content-Type": "application/json" }
  response <- send $ Http.post url headers (JSON.print body)
  either Eff.fail pure $ decodeSubmission response

-- V1 status decides whether to poll. The optional publish disposition also
-- retains the distinction between an active duplicate and an existing release.
decodeSubmission :: Response -> Either ClientError SubmissionResult
decodeSubmission { status, body }
  | status == 200 || status == 201 = do
      { jobId, disposition } <- decode "response" V1.publishJobResponseCodec body
      pure { jobId, disposition, created: status == 201 }
  | otherwise = Left $ HttpError status body

fetchJob :: forall s. URL -> V1.JobId -> Maybe DateTime -> Eff s ClientError V1.Job
fetchJob baseUrl (V1.JobId jobId) since = do
  let url = baseUrl <> "/v1/jobs/" <> jobId <> "?level=NOTICE" <> maybe "" (append "&since=" <<< Internal.Codec.formatIso8601) since
  { status, body } <- send $ Http.send $ Request.new url { method: GET }
  unless (status == 200) $ Eff.fail $ HttpError status body
  either Eff.fail pure $ decode "job" V1.jobCodec body

decode :: forall a. String -> CJ.Codec a -> String -> Either ClientError a
decode what codec body = lmap (DecodeError what) do
  json <- JSON.parse body
  lmap CJ.DecodeError.print $ CJ.decode codec json

send :: forall s. Eff s Error Response -> Eff s ClientError Response
send = Eff.mapError describe <<< Retry.once 30_000
  where
  describe Retry.TimedOut = NetworkError "Registry API request timed out"
  describe (Retry.Rejected err) = NetworkError (Exception.message err)
