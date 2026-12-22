-- | Each key type determines one value type. Consumers define their own keys;
-- | only caches backed by files need a serialization format.
module Registry.App.Effect.Cache
  ( Cache
  , Handler
  , make
  , get
  , put
  , delete
  , class CacheKey
  , keyId
  , class FsEncodable
  , encoding
  , FsEncoding
  , json
  , buffer
  , memory
  , fs
  , layered
  ) where

import Registry.App.Prelude

import Codec.JSON.DecodeError as CJ.DecodeError
import Data.Codec.JSON as CJ
import Data.Map as Map
import Data.Maybe as Maybe
import Data.String as String
import Effect.Aff as Aff
import Effect.Ref as Ref
import Iris.Effect (class Has)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import JSURI as JSURI
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris

class CacheKey :: Type -> Type -> Constraint
class CacheKey key value | key -> value where
  keyId :: key -> String

newtype Cache key value = Cache (Handler key value)

type role Cache nominal nominal

type Handler key value =
  { get :: forall s e. Has Log s => key -> Eff s e (Maybe value)
  , put :: forall s e. Has Log s => key -> value -> Eff s e Unit
  , delete :: forall s e. Has Log s => key -> Eff s e Unit
  }

make :: forall k a. CacheKey k a => Handler k a -> Cache k a
make = Cache

get :: forall k a s e. Has Log s => Cache k a -> k -> Eff s e (Maybe a)
get (Cache handler) = handler.get

put :: forall k a s e. Has Log s => Cache k a -> k -> a -> Eff s e Unit
put (Cache handler) = handler.put

delete :: forall k a s e. Has Log s => Cache k a -> k -> Eff s e Unit
delete (Cache handler) = handler.delete

memory :: forall key value m. CacheKey key value => MonadEffect m => m (Cache key value)
memory = do
  ref <- liftEffect $ Ref.new Map.empty
  pure $ Cache
    { get: \key -> Eff.liftEffect $ Map.lookup (keyId key) <$> Ref.read ref
    , put: \key value -> Eff.liftEffect $ Ref.modify_ (Map.insert (keyId key) value) ref
    , delete: \key -> Eff.liftEffect $ Ref.modify_ (Map.delete (keyId key)) ref
    }

-- | Populate the front cache on a miss and write through to both layers.
layered :: forall k a. Cache k a -> Cache k a -> Cache k a
layered (Cache front) (Cache back) = Cache
  { get: \key -> front.get key >>= case _ of
      Nothing -> do
        entry <- back.get key
        for_ entry (front.put key)
        pure entry
      hit -> pure hit
  , put: \key value -> front.put key value *> back.put key value
  , delete: \key -> front.delete key *> back.delete key
  }

class CacheKey key value <= FsEncodable key value | key -> value where
  encoding :: Proxy key -> FsEncoding value

type FsEncoding a =
  { read :: FilePath -> Aff (Either CJ.DecodeError a)
  , write :: FilePath -> a -> Aff Unit
  }

json :: forall a. CJ.Codec a -> FsEncoding a
json codec =
  { read: \path -> parseJson codec <$> FS.Aff.readTextFile UTF8 path
  , write: writeJsonFile codec
  }

buffer :: FsEncoding Buffer
buffer = { read: map Right <<< FS.Aff.readFile, write: FS.Aff.writeFile }

fs :: forall key value. FsEncodable key value => FilePath -> Cache key value
fs dir = Cache
  { get: \key -> do
      let path = cachePath dir (keyId key)
      Iris.fromAff (Aff.attempt (format.read path)) >>= case _ of
        Left _ -> pure Nothing
        Right (Right value) -> pure (Just value)
        Right (Left err) -> do
          Log.error $ "Could not decode cache entry at " <> path <> ": " <> CJ.DecodeError.print err
          deletePath path
          pure Nothing
  , put: \key value -> do
      let path = cachePath dir (keyId key)
      Iris.fromAff (Aff.attempt (format.write path value)) >>= case _ of
        Left err -> Log.warn $ "Failed to write cache entry at " <> path <> ": " <> Aff.message err
        Right _ -> pure unit
  , delete: \key -> deletePath (cachePath dir (keyId key))
  }
  where
  format = encoding (Proxy :: Proxy key)

deletePath :: forall s e. Has Log s => FilePath -> Eff s e Unit
deletePath path = Iris.fromAff (Aff.attempt (FS.Aff.unlink path)) >>= case _ of
  Left err -> Log.warn $ "Failed to delete cache entry at " <> path <> ": " <> Aff.message err
  Right _ -> Log.debug $ "Deleted cache entry at " <> path

cachePath :: FilePath -> String -> FilePath
cachePath dir key = do
  let
    filename = Maybe.maybe' (\_ -> unsafeCrashWith ("Unable to encode " <> key <> " as a safe file path.")) identity
      $ JSURI.encodeURIComponent
      $ String.replaceAll (String.Pattern "@") (String.Replacement "$")
      $ String.replaceAll (String.Pattern "/") (String.Replacement "_")
      $ String.replaceAll (String.Pattern " ") (String.Replacement "__") key
  Path.concat [ dir, filename ]
