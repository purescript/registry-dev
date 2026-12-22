-- | Consumers define either a key type for a collection of like values or a
-- | row of named entries of different types. Only files need a codec.
module Registry.App.Effect.Cache
  ( Cache
  , Handler
  , make
  , class Store
  , get
  , put
  , delete
  , Family
  , family
  , alter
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
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Symbol (class IsSymbol)
import Effect.Aff as Aff
import Effect.Ref as Ref
import Iris.Effect (class Has)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Prim.Row as Row
import Record as Record
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris
import Registry.Sha256 as Sha256

class CacheKey :: Type -> Type -> Constraint
class CacheKey key value | key -> value where
  keyId :: key -> String

newtype Cache key value = Cache (Handler key value)

type role Cache nominal nominal

type Handler key value =
  { get :: forall s e. key -> Eff s e (Maybe value)
  , put :: forall s e. key -> value -> Eff s e Unit
  , delete :: forall s e. key -> Eff s e Unit
  }

make :: forall k a. CacheKey k a => Handler k a -> Cache k a
make = Cache

class Store store key value | store key -> value where
  get :: forall s e. store -> key -> Eff s e (Maybe value)
  put :: forall s e. store -> key -> value -> Eff s e Unit
  delete :: forall s e. store -> key -> Eff s e Unit

instance Store (Cache k a) k a where
  get (Cache handler) = handler.get
  put (Cache handler) = handler.put
  delete (Cache handler) = handler.delete

-- | One in-memory store with a fixed set of keys. Each label selects a
-- | `Maybe a` field, so the row determines the value type for that key.
newtype Family row = Family (Ref (Record row))

type role Family nominal

family :: forall row m. MonadEffect m => Record row -> m (Family row)
family initial = liftEffect $ Family <$> Ref.new initial

instance (IsSymbol label, Row.Cons label (Maybe a) rest row) => Store (Family row) (Proxy label) a where
  get (Family ref) key = Eff.liftEffect $ Record.get key <$> Ref.read ref
  put cache key value = Eff.liftEffect $ alter cache key (const (Just value))
  delete cache key = Eff.liftEffect $ alter cache key (const Nothing)

-- | Keep the read and update in one synchronous step, including in finalizers.
alter :: forall row label a rest. IsSymbol label => Row.Cons label (Maybe a) rest row => Family row -> Proxy label -> (Maybe a -> Maybe a) -> Effect Unit
alter (Family ref) key f = Ref.modify_ (Record.modify key f) ref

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

fs :: forall @key value s e. Has Log s => FsEncodable key value => FilePath -> Eff s e (Cache key value)
fs dir = do
  services <- Eff.capture @Log
  pure $ Cache
    { get: \key -> Eff.provide services do
        path <- cachePath dir (keyId key)
        Iris.fromAff (Aff.attempt (format.read path)) >>= case _ of
          Left _ -> pure Nothing
          Right (Right value) -> pure (Just value)
          Right (Left err) -> do
            Log.error $ "Could not decode cache entry at " <> path <> ": " <> CJ.DecodeError.print err
            deletePath path
            pure Nothing
    , put: \key value -> Eff.provide services do
        path <- cachePath dir (keyId key)
        Iris.fromAff (Aff.attempt (format.write path value)) >>= case _ of
          Left err -> Log.warn $ "Failed to write cache entry at " <> path <> ": " <> Aff.message err
          Right _ -> pure unit
    , delete: \key -> Eff.provide services $ cachePath dir (keyId key) >>= deletePath
    }
  where
  format = encoding (Proxy :: Proxy key)

deletePath :: forall s e. Has Log s => FilePath -> Eff s e Unit
deletePath path = Iris.fromAff (Aff.attempt (FS.Aff.unlink path)) >>= case _ of
  Left err -> Log.warn $ "Failed to delete cache entry at " <> path <> ": " <> Aff.message err
  Right _ -> Log.debug $ "Deleted cache entry at " <> path

-- Simple names include the tarballs read by VerifyIntegrity --local. The old
-- encoder never emitted a literal @, so dynamic keys cannot hit legacy files.
cachePath :: forall s e. FilePath -> String -> Eff s e FilePath
cachePath dir key = do
  let simple c = c >= 'a' && c <= 'z' || c >= '0' && c <= '9' || c == '-' || c == '.'
  if key /= "" && key /= "." && key /= ".." && CodeUnits.length key <= 255 && all simple (CodeUnits.toCharArray key) then
    pure $ Path.concat [ dir, key ]
  else do
    digest <- Eff.liftEffect $ Sha256.hashString (stringifyJson CJ.string key)
    let filename = String.replaceAll (String.Pattern "/") (String.Replacement "_") (Sha256.print digest)
    pure $ Path.concat [ dir, "v2@" <> filename ]
