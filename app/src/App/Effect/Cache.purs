-- | Best-effort disk storage shared by the GitHub, storage and build caches.
module Registry.App.Effect.Cache (getJson, putJson, getBuffer, putBuffer, delete) where

import Registry.App.Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Codec.JSON as CJ
import Data.Maybe as Maybe
import Data.String as String
import Effect.Aff as Aff
import Iris.Effect (class Has)
import Iris.Effect.Eff (Eff)
import JSURI as JSURI
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris

getJson :: forall s e a. Has Log s => FilePath -> String -> CJ.Codec a -> Eff s e (Maybe a)
getJson dir key codec = do
  let path = cachePath dir key
  Iris.fromAff (Aff.attempt (FS.Aff.readTextFile UTF8 path)) >>= case _ of
    Left _ -> pure Nothing
    Right contents -> case parseJson codec contents of
      Right value -> pure (Just value)
      Left err -> do
        Log.error $ "Could not decode cache entry for " <> key <> " at path " <> path <> ": " <> CJ.DecodeError.print err
        delete dir key
        pure Nothing

putJson :: forall s e a. Has Log s => FilePath -> String -> CJ.Codec a -> a -> Eff s e Unit
putJson dir key codec value = write dir key \path -> writeJsonFile codec path value

getBuffer :: forall s e. FilePath -> String -> Eff s e (Maybe Buffer)
getBuffer dir key = Iris.fromAff $ hush <$> Aff.attempt (FS.Aff.readFile (cachePath dir key))

putBuffer :: forall s e. Has Log s => FilePath -> String -> Buffer -> Eff s e Unit
putBuffer dir key value = write dir key \path -> FS.Aff.writeFile path value

write :: forall s e. Has Log s => FilePath -> String -> (FilePath -> Aff Unit) -> Eff s e Unit
write dir key save = do
  let path = cachePath dir key
  Iris.fromAff (Aff.attempt (save path)) >>= case _ of
    Left err -> Log.warn $ "Failed to write cache entry for " <> key <> " at path " <> path <> ": " <> Aff.message err
    Right _ -> pure unit

delete :: forall s e. Has Log s => FilePath -> String -> Eff s e Unit
delete dir key = do
  let path = cachePath dir key
  Iris.fromAff (Aff.attempt (FS.Aff.unlink path)) >>= case _ of
    Left err -> Log.warn $ "Failed to delete cache entry for " <> key <> " at path " <> path <> ": " <> Aff.message err
    Right _ -> Log.debug $ "Deleted cache entry for " <> key

cachePath :: FilePath -> String -> FilePath
cachePath dir key = do
  let
    filename = Maybe.maybe' (\_ -> unsafeCrashWith ("Unable to encode " <> key <> " as a safe file path.")) identity
      $ JSURI.encodeURIComponent
      $ String.replaceAll (String.Pattern "@") (String.Replacement "$")
      $ String.replaceAll (String.Pattern "/") (String.Replacement "_")
      $ String.replaceAll (String.Pattern " ") (String.Replacement "__") key
  Path.concat [ dir, filename ]
