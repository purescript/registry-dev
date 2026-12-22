module Registry.App.Http (Response, download, getText, post, send) where

import Registry.App.Prelude

import Data.HTTP.Method (Method(..))
import Data.Time.Duration (Milliseconds(..))
import Effect.Exception (Error)
import Effect.Exception as Exception
import Effect.Uncurried as Uncurried
import Fetch.Internal.RequestBody (class ToRequestBody)
import Fetch.Internal.RequestBody as Body
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import JS.Fetch as Fetch
import JS.Fetch.Headers (Headers)
import JS.Fetch.Headers as Headers
import JS.Fetch.Request (Request)
import JS.Fetch.Request as Request
import JS.Fetch.Response as Response
import Node.Buffer as Buffer
import Promise.Aff as Promise
import Record as Record
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Retry as Retry
import Registry.Foreign.Abort as Abort

type Response = { status :: Int, body :: String }

-- The high-level fetch canceler ends at the headers. Keep the signal alive
-- until the body is consumed, including when a sibling fails mid-download.
request :: forall s a. Effect Request -> (Response.Response -> Aff a) -> Eff s Error a
request makeRequest readBody = Iris.tryAff $ Abort.withSignal \signal -> do
  req <- liftEffect makeRequest
  response <- Promise.toAffE $ Fetch.fetchWithOptions req { signal }
  readBody response

-- One attempt. Polling and health checks have their own scheduling policies.
send :: forall s. Effect Request -> Eff s Error Response
send makeRequest = request makeRequest \response -> do
  body <- Promise.toAffE $ Response.text response
  pure { status: Response.status response, body }

-- Request.new does not expose redirect. Reject 307/308 instead of resending a write.
post :: forall s a. ToRequestBody a => URL -> Headers -> a -> Eff s Error Response
post url headers body = send $ Uncurried.runEffectFn2 Request._unsafeNew url
  $ Record.insert (Proxy :: Proxy "redirect") "error"
  $ Request.convert { method: POST, headers, body: Body.toRequestBody body }

download :: forall s. URL -> Eff s String Buffer
download url = get url Headers.empty \response -> do
  bytes <- Promise.toAffE $ Response.arrayBuffer response
  liftEffect $ Buffer.fromArrayBuffer bytes

getText :: forall s. URL -> Headers -> Eff s String String
getText url headers = get url headers (Promise.toAffE <<< Response.text)

data RequestError = Network Error | Status Int String

get :: forall s a. URL -> Headers -> (Response.Response -> Aff a) -> Eff s String a
get url headers readBody = Eff.mapError describe $ Retry.run (Milliseconds 5_000.0) retryable do
  result <- Eff.mapError Network $ request (Request.new url { headers }) \response -> do
    let status = Response.status response
    if status >= 400 then Left <<< Status status <$> Promise.toAffE (Response.text response)
    else Right <$> readBody response
  either Eff.fail pure result
  where
  retryable _ Retry.TimedOut = true
  retryable attempt (Retry.Rejected (Status status _)) = status >= 500 && attempt < 3
  retryable _ _ = false

  describe Retry.TimedOut = "Connection timed out"
  describe (Retry.Rejected (Network err)) = "HTTP error: " <> Exception.message err
  describe (Retry.Rejected (Status status body)) = "HTTP " <> show status <> ": " <> body
