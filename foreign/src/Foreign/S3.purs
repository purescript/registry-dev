module Registry.Foreign.S3
  ( ACL(..)
  , S3
  , Space
  , SpaceKey
  , connect
  , deleteAllObjects
  , deleteObject
  , isTransientError
  , listObjects
  , objectExists
  , putObject
  ) where

import Prelude

import Control.Promise (Promise)
import Control.Promise as Promise
import Data.JSDate (JSDate)
import Data.Traversable (for)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception (Error)
import Effect.Uncurried (EffectFn2, EffectFn3, runEffectFn2, runEffectFn3)
import JS.Fetch.AbortController (AbortSignal)
import Node.Buffer (Buffer)
import Registry.Foreign.Abort as Abort

foreign import data S3 :: Type

type Space = { conn :: S3, bucket :: String }

type SpaceKey = { key :: String, secret :: String }

foreign import connectImpl :: EffectFn2 SpaceKey String S3

connect :: forall m. MonadEffect m => SpaceKey -> String -> String -> m Space
connect key region bucket = do
  conn <- liftEffect $ runEffectFn2 connectImpl key region
  pure { bucket, conn }

-- Add more params as needed:
-- https://docs.aws.amazon.com/AWSJavaScriptSDK/latest/AWS/S3.html#listObjectsV2-property
type JSListParams =
  { "Bucket" :: String
  , "Prefix" :: String
  }

type JSListResponse =
  { "Key" :: String
  , "LastModified" :: JSDate
  , "ETag" :: String
  , "Size" :: Int
  , "StorageClass" :: String
  }

type ListParams = { prefix :: String }
type ListResponse = { key :: String, size :: Int, eTag :: String }

foreign import listObjectsImpl :: EffectFn3 S3 JSListParams AbortSignal (Promise (Array JSListResponse))

listObjects :: forall m. MonadAff m => Space -> ListParams -> m (Array ListResponse)
listObjects space params = do
  let jsParams = { "Bucket": space.bucket, "Prefix": params.prefix }
  jsObjs <- liftAff $ Abort.withSignal \signal -> Promise.toAffE (runEffectFn3 listObjectsImpl space.conn jsParams signal)
  for jsObjs \obj -> pure { key: obj."Key", size: obj."Size", eTag: obj."ETag" } -- TODO: pull more props if needed

-- Add more params as needed:
-- https://docs.aws.amazon.com/AWSJavaScriptSDK/latest/AWS/S3.html#putObject-property
type JSPutParams =
  { "Bucket" :: String
  , "Key" :: String
  , "Body" :: Buffer -- TODO: the SDK also accepts a string here, but we don't need that right now
  , "ACL" :: String -- SDK supports more, but DO only supports "private" and "public-read"
  }

type JSPutResponse = { "ETag" :: String }

data ACL = Private | PublicRead
type PutParams = { key :: String, body :: Buffer, acl :: ACL }
type PutResponse = { eTag :: String }

foreign import putObjectImpl :: EffectFn3 S3 JSPutParams AbortSignal (Promise JSPutResponse)

putObject :: forall m. MonadAff m => Space -> PutParams -> m PutResponse
putObject space params = do
  let
    jsACL = case params.acl of
      Private -> "private"
      PublicRead -> "public-read"
  let jsParams = { "Bucket": space.bucket, "Key": params.key, "Body": params.body, "ACL": jsACL }
  res <- liftAff $ Abort.withSignal \signal -> Promise.toAffE (runEffectFn3 putObjectImpl space.conn jsParams signal)
  pure { eTag: res."ETag" }

type JSObjectParams =
  { "Bucket" :: String
  , "Key" :: String
  }

type ObjectParams = { key :: String }

foreign import isTransientError :: Error -> Boolean

foreign import objectExistsImpl :: EffectFn3 S3 JSObjectParams AbortSignal (Promise Boolean)

-- | Check the exact key. Only a NotFound response means absence.
objectExists :: forall m. MonadAff m => Space -> ObjectParams -> m Boolean
objectExists space params = do
  let jsParams = { "Bucket": space.bucket, "Key": params.key }
  liftAff $ Abort.withSignal \signal -> Promise.toAffE (runEffectFn3 objectExistsImpl space.conn jsParams signal)

-- https://docs.aws.amazon.com/AWSJavaScriptSDK/latest/AWS/S3.html#deleteObject-property
type JSDeleteResponse =
  { "DeleteMarker" :: Boolean
  , "VersionId" :: String
  , "RequestCharged" :: String
  }

foreign import deleteObjectImpl :: EffectFn3 S3 JSObjectParams AbortSignal (Promise JSDeleteResponse)

type DeleteResponse =
  { deleteMarker :: Boolean
  , versionId :: String
  , requestCharged :: String
  }

deleteObject :: forall m. MonadAff m => Space -> ObjectParams -> m DeleteResponse
deleteObject space params = do
  let jsParams = { "Bucket": space.bucket, "Key": params.key }
  result <- liftAff $ Abort.withSignal \signal -> Promise.toAffE (runEffectFn3 deleteObjectImpl space.conn jsParams signal)
  pure
    { deleteMarker: result."DeleteMarker"
    , versionId: result."VersionId"
    , requestCharged: result."RequestCharged"
    }

type JSDeleteAllParams = { "Bucket" :: String }
type JSDeleteAllResponse = { deleted :: Int }

foreign import deleteAllObjectsImpl :: EffectFn2 S3 JSDeleteAllParams (Promise JSDeleteAllResponse)

-- | Delete all objects in a bucket. Lists with pagination and deletes in batches of 1000.
-- | Returns the total number of objects deleted.
deleteAllObjects :: forall m. MonadAff m => Space -> m Int
deleteAllObjects space = do
  let jsParams = { "Bucket": space.bucket }
  result <- liftAff $ Promise.toAffE (runEffectFn2 deleteAllObjectsImpl space.conn jsParams)
  pure result.deleted
