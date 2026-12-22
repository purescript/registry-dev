-- | An effect for the Pursuit API.
module Registry.App.Effect.Pursuit where

import Registry.App.Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Array as Array
import Data.Codec.JSON as CJ
import Data.Map as Map
import Data.Profunctor as Profunctor
import Data.Time.Duration (Milliseconds(..))
import Effect.Exception as Exception
import Iris.Effect (class Has, None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import JS.Fetch.Headers as Headers
import JSON as JSON
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Http as Http
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Retry as Retry
import Registry.App.Legacy.LenientVersion (LenientVersion(..))
import Registry.App.Legacy.LenientVersion as LenientVersion
import Registry.Foreign.Gzip as Gzip
import Registry.Foreign.Octokit (GitHubToken(..))
import Registry.PackageName as PackageName
import Registry.Version as Version

-- | An effect for interacting with Pursuit
newtype Pursuit = Pursuit
  { publish :: JSON -> Eff None String Unit
  , getPublishedVersions :: PackageName -> Eff None String (Map Version URL)
  }

-- | Publish a package to Pursuit using the JSON output of the compiler.
publish :: forall s. Has Pursuit s => JSON -> Eff s String Unit
publish json = Eff.call \(Pursuit ops) -> ops.publish json

-- | List published versions from Pursuit
getPublishedVersions :: forall s. Has Pursuit s => PackageName -> Eff s String (Map Version URL)
getPublishedVersions name = Eff.call \(Pursuit ops) -> ops.getPublishedVersions name

-- | Skip all calls to Pursuit.
readOnly :: Pursuit
readOnly = Pursuit
  { publish: \_ -> pure unit
  , getPublishedVersions: \_ -> pure Map.empty
  }

-- | Execute HTTP requests using the provided auth token.
live :: forall s e. Has Log s => GitHubToken -> URL -> Eff s e Pursuit
live (GitHubToken token) pursuitApiUrl = do
  services <- Eff.capture @Log
  pure $ Pursuit
    { publish: \payload -> Eff.provide services do
        Log.debug "Pushing to Pursuit..."

        gzipped <- Iris.fromAff $ Gzip.compress (JSON.print payload)
        let
          describe Retry.TimedOut = "Pursuit publishing timed out. Check whether the docs were published before retrying."
          describe (Retry.Rejected err) = "Pursuit publishing failed with an HTTP error: " <> Exception.message err
          headers = Headers.fromRecord
            { "Accept": "application/json"
            , "Content-Encoding": "gzip"
            , "Authorization": "token " <> token
            }
        { status, body } <- Eff.mapError describe $ Retry.once (Milliseconds 30_000.0) $ Http.post (pursuitApiUrl <> "/packages") headers gzipped
        unless (status == 201) do
          Log.error $ "Pursuit publishing failed with status " <> show status <> " and body\n" <> body
          Eff.fail $ "Expected to receive a 201 status from Pursuit, but received " <> show status <> " instead."
        Log.debug "Received 201 status, which indicates the upload was successful."

    , getPublishedVersions: \pname -> Eff.provide services do
        let name = PackageName.print pname
        let url = Array.fold [ pursuitApiUrl, "/packages/purescript-" <> name <> "/available-versions" ]
        Log.debug $ "Checking if package docs for " <> name <> " are published on Pursuit using endpoint " <> url
        let headers = Headers.fromRecord { accept: "application/json" }
        text <- Eff.catch (Http.getText url headers) \err -> do
          Log.error $ "Could not fetch published versions from Pursuit: " <> err
          Eff.fail $ "Could not reach Pursuit to determine published versions for " <> name
        case parseJson availableVersionsCodec text of
          Left error -> do
            let printed = CJ.DecodeError.print error
            Log.error $ "Failed to decode body " <> text <> "\n with error: " <> printed
            Eff.fail $ "Received a response from Pursuit, but it could not be decoded:\n\n" <> printed <> "\n\ncc: @purescript/packaging"
          Right versions -> do
            Log.debug "Found versions from Pursuit!"
            pure versions
    }

-- The Pursuit /available-versions endpoint returns versions as a tuple of the
-- version number and documentation URL, represented as a two-element array.
-- [["2.0.0","https://pursuit.purescript.org/packages/purescript-halogen/2.0.0"]]
availableVersionsCodec :: CJ.Codec (Map Version URL)
availableVersionsCodec = Profunctor.dimap toRep fromRep (CJ.array (CJ.array CJ.string))
  where
  toRep = map (\(Tuple version url) -> [ Version.print version, url ]) <<< Map.toUnfoldable
  fromRep = Map.fromFoldable <<< Array.mapMaybe \array -> do
    rawVersion <- Array.index array 0
    LenientVersion { version } <- hush $ LenientVersion.parse rawVersion
    url <- Array.index array 1
    pure $ Tuple version url
