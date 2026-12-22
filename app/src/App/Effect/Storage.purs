-- | An effect for reading and writing to the registry storage backend.
module Registry.App.Effect.Storage
  ( IntegrityCheck
  , Storage(..)
  , delete
  , download
  , live
  , query
  , readOnly
  , upload
  ) where

import Registry.App.Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Set as Set
import Data.String as String
import Effect.Aff as Aff
import Effect.Exception as Exception
import Fetch.Retry as Fetch
import Iris.Effect (class Has, None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.Buffer as Buffer
import Node.FS.Aff as FS.Aff
import Registry.App.Effect.Cache as Cache
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Iris.Aff as Iris
import Registry.Foreign.S3 as S3
import Registry.PackageName as PackageName
import Registry.Sha256 as Sha256
import Registry.Version as Version

-- | Expected integrity values for downloaded packages.
type IntegrityCheck = { hash :: Sha256, bytes :: Number }

-- | The Storage effect, which describes uploading, downloading, and deleting
-- | tarballs from the registry storage backend.
newtype Storage = Storage
  { upload :: PackageName -> Version -> FilePath -> Eff None String Unit
  , download :: PackageName -> Version -> FilePath -> IntegrityCheck -> Eff None String Unit
  , delete :: PackageName -> Version -> Eff None String Unit
  , query :: PackageName -> Eff None String (Set Version)
  }

-- | Upload a package tarball to the storage backend from the given path.
upload :: forall s. Has Storage s => PackageName -> Version -> FilePath -> Eff s String Unit
upload name version file = Eff.call \(Storage ops) -> ops.upload name version file

-- | Download a package tarball from the storage backend to the given path,
-- | verifying its integrity against the expected hash and size.
download :: forall s. Has Storage s => PackageName -> Version -> FilePath -> IntegrityCheck -> Eff s String Unit
download name version file integrity = Eff.call \(Storage ops) -> ops.download name version file integrity

-- | Delete a package tarball from the storage backend.
delete :: forall s. Has Storage s => PackageName -> Version -> Eff s String Unit
delete name version = Eff.call \(Storage ops) -> ops.delete name version

-- | Query what tarballs exist for a package in the storage backend
query :: forall s. Has Storage s => PackageName -> Eff s String (Set Version)
query name = Eff.call \(Storage ops) -> ops.query name

cacheKey :: PackageName -> Version -> String
cacheKey name version = PackageName.print name <> "-" <> Version.print version

formatPackagePath :: PackageName -> Version -> String
formatPackagePath name version = Array.fold
  [ PackageName.print name
  , "/"
  , Version.print version
  , ".tar.gz"
  ]

parsePackagePath :: String -> Either String { name :: PackageName, version :: Version }
parsePackagePath input = do
  filePath <- String.stripSuffix (String.Pattern ".tar.gz") input
    # note ("Missing .tar.gz suffix: " <> input)
  case String.split (String.Pattern "/") filePath of
    [ namePart, versionPart ] ->
      { name: _, version: _ }
        <$> PackageName.parse namePart
        <*> Version.parse versionPart
    parts -> Left
      if Array.length parts > 2 then "Too many parts in path: " <> input
      else "Too few parts in path: " <> input

formatPackageUrl :: URL -> PackageName -> Version -> URL
formatPackageUrl s3ApiUrl name version = s3ApiUrl <> "/" <> formatPackagePath name version

connectS3 :: forall s. Has Log s => S3.SpaceKey -> URL -> Eff s String S3.Space
connectS3 key space = do
  let bucket = "purescript-registry"
  Log.debug $ "Connecting to the bucket " <> bucket <> " at space " <> space <> " with public key " <> key.key
  Iris.fromAff (withRetryOnTimeout (Aff.attempt (S3.connect key space bucket))) >>= case _ of
    Cancelled ->
      Eff.fail "Timed out when attempting to connect to S3 storage backend."
    Failed err -> do
      Log.error $ "Failed to connect to S3 due to an exception: " <> Aff.message err
      Eff.fail "Could not connect to storage backend."
    Succeeded connection -> do
      Log.debug "Connected to S3!"
      pure connection

-- | Handle package storage using a remote S3 bucket.
live :: forall s e. Has Log s => { s3 :: S3.SpaceKey, cache :: FilePath, s3ApiUrl :: URL, s3BucketUrl :: URL } -> Eff s e Storage
live { s3: key, cache, s3ApiUrl, s3BucketUrl } = do
  services <- Eff.capture @Log
  pure $ Storage
    { query: \name -> Eff.provide services do
        s3 <- connectS3 key s3BucketUrl
        resources <- withRetryListObjects s3 name
        pure $ Set.fromFoldable $ resources >>= \resource -> do
          { name: parsedName, version } <- Array.fromFoldable $ parsePackagePath resource
          version <$ guard (name == parsedName)

    , download: \name version path integrity -> Eff.provide services $ downloadPackage cache s3ApiUrl name version path integrity
    , upload: \name version path -> Eff.provide services do
        let
          package = formatPackageVersion name version
          packagePath = formatPackagePath name version

        buffer <- Iris.fromAff (Aff.attempt (FS.Aff.readFile path)) >>= case _ of
          Left error -> do
            Log.error $ "Failed to read contents of " <> package <> " at path " <> path <> ": " <> Aff.message error
            Eff.fail $ "Could not upload package " <> package <> " due to a file system error."
          Right buf ->
            pure buf

        Log.debug $ "Read file for " <> package <> ", now uploading to " <> packagePath <> "..."
        s3 <- connectS3 key s3BucketUrl
        published <- withRetryListObjects s3 name
        if Array.elem packagePath published then do
          Log.error $ packagePath <> " already exists on S3."
          let packageUrl = formatPackageUrl s3ApiUrl name version
          Eff.fail $ "Could not upload " <> package <> " because a package at " <> packageUrl <> " already exists."
        else do
          Log.debug $ "Uploading release to the bucket at path " <> packagePath
          let putParams = { key: packagePath, body: buffer, acl: S3.PublicRead }
          Iris.fromAff (withRetryOnTimeout (Aff.attempt (S3.putObject s3 putParams))) >>= case _ of
            Cancelled -> do
              Log.error "Failed to upload object to S3 because the process timed out."
              Eff.fail $ "Could not upload package " <> package <> " due to an error connecting to the storage backend."
            Failed error -> do
              Log.error $ "Failed to upload object to S3 because of an exception: " <> Aff.message error
              Eff.fail $ "Could not upload package " <> package <> " due to an error connecting to the storage backend."
            Succeeded _ ->
              Log.info $ "Uploaded " <> package <> " to the bucket at path " <> packagePath

    , delete: \name version -> Eff.provide services do
        let
          package = formatPackageVersion name version
          packagePath = formatPackagePath name version

        Log.debug $ "Deleting " <> package
        s3 <- connectS3 key s3BucketUrl
        published <- withRetryListObjects s3 name
        if Array.elem packagePath published then do
          Log.debug $ "Deleting release from the bucket at path " <> packagePath
          let deleteParams = { key: packagePath }
          Iris.fromAff (withRetryOnTimeout (Aff.attempt (S3.deleteObject s3 deleteParams))) >>= case _ of
            Cancelled -> do
              Log.error $ "Timed out when attempting to delete the release of " <> package <> " from S3 at the path " <> packagePath
              Eff.fail $ "Could not delete " <> package <> " from the storage backend."
            Failed error -> do
              Log.error $ "Failed to delete object from S3 because of an exception: " <> Aff.message error
              Eff.fail $ "Could not delete package " <> package <> " due to an error connecting to the storage backend."
            Succeeded _ -> do
              Log.debug $ "Deleted release of " <> package <> " from S3 at the path " <> packagePath
              Cache.delete cache (cacheKey name version)
        else do
          Log.error $ packagePath <> " does not exist on S3 (available: " <> String.joinWith ", " published <> ")"
          Eff.fail $ "Could not delete " <> package <> " because it does not exist in the storage backend."
    }

-- | A storage effect that reads from the registry but does not write to it.
readOnly :: forall s e. Has Log s => { cache :: FilePath, s3ApiUrl :: URL } -> Eff s e Storage
readOnly { cache, s3ApiUrl } = do
  services <- Eff.capture @Log
  pure $ Storage
    { query: \_ -> Eff.fail "Cannot query in read-only mode."
    , download: \name version path integrity -> Eff.provide services $ downloadPackage cache s3ApiUrl name version path integrity
    , upload: \name version path -> Eff.provide services do
        let package = formatPackageVersion name version
        let packageUrl = formatPackageUrl s3ApiUrl name version
        Log.warn $ "Requested upload of " <> package <> " to url " <> packageUrl <> " but this interpreter is read-only. Caching tarball locally."
        buffer <- Iris.fromAff (Aff.attempt (FS.Aff.readFile path)) >>= case _ of
          Left error -> do
            Log.error $ "Failed to read tarball for " <> package <> " at path " <> path <> ": " <> Aff.message error
            Eff.fail $ "Could not cache package " <> package <> " due to a file system error."
          Right buf ->
            pure buf
        Cache.putBuffer cache (cacheKey name version) buffer

    , delete: \name version -> Eff.provide services do
        let packageUrl = formatPackageUrl s3ApiUrl name version
        Log.warn $ "Requested deletion of " <> formatPackageVersion name version <> " from url " <> packageUrl <> " but this interpreter is read-only."
    }

downloadPackage :: forall s. Has Log s => FilePath -> URL -> PackageName -> Version -> FilePath -> IntegrityCheck -> Eff s String Unit
downloadPackage cache s3ApiUrl name version path integrity = do
  let
    package = formatPackageVersion name version
    key = cacheKey name version
    downloadFresh = do
      buffer <- downloadS3 s3ApiUrl name version integrity
      Cache.putBuffer cache key buffer
      pure buffer
  buffer <- Cache.getBuffer cache key >>= case _ of
    Nothing -> downloadFresh
    Just cached -> do
      archiveHash <- Eff.liftEffect $ Sha256.hashBuffer cached
      archiveSize <- Eff.liftEffect $ Buffer.size cached
      if archiveHash == integrity.hash && Int.toNumber archiveSize == integrity.bytes then
        pure cached
      else do
        Log.warn $ "Cached tarball for " <> package <> " failed integrity check, evicting and re-downloading..."
        Cache.delete cache key
        downloadFresh
  Iris.fromAff (Aff.attempt (FS.Aff.writeFile path buffer)) >>= case _ of
    Left error -> do
      Log.error $ "Downloaded " <> package <> " but failed to write it to the file at path " <> path <> ":\n" <> Aff.message error
      Eff.fail $ "Could not save downloaded package " <> package <> " due to an internal error."
    Right _ -> pure unit

-- | An implementation for downloading packages from the registry using `Aff` requests.
-- | Verifies the downloaded package's integrity against the expected hash and size.
downloadS3 :: forall s. Has Log s => URL -> PackageName -> Version -> IntegrityCheck -> Eff s String Buffer
downloadS3 s3ApiUrl name version expected = do
  let package = formatPackageVersion name version
  let packageUrl = formatPackageUrl s3ApiUrl name version

  Log.debug $ "Downloading " <> package <> " from " <> packageUrl
  response <- Iris.fromAff $ Fetch.withRetryRequest packageUrl {}

  case response of
    Cancelled -> do
      Log.error $ "Failed to download " <> package <> " from " <> packageUrl <> " because of a connection timeout."
      Eff.fail $ "Failed to download " <> package <> " from the storage backend."
    Failed (Fetch.FetchError error) -> do
      Log.error $ "Failed to download " <> package <> " from " <> packageUrl <> " because of an HTTP error: " <> Exception.message error
      Eff.fail $ "Could not download " <> package <> " from the storage backend."
    Failed (Fetch.StatusError { status, arrayBuffer: arrayBufferAff }) -> do
      arrayBuffer <- Iris.fromAff arrayBufferAff
      buffer <- Eff.liftEffect $ Buffer.fromArrayBuffer arrayBuffer
      bodyString <- Eff.liftEffect $ Buffer.toString UTF8 (buffer :: Buffer)
      Log.error $ "Failed to download " <> package <> " from " <> packageUrl <> " because of a bad status code (" <> show status <> ") with body " <> bodyString
      Eff.fail $ "Could not download " <> package <> " from the storage backend."
    Succeeded { arrayBuffer: arrayBufferAff } -> do
      arrayBuffer <- Iris.fromAff arrayBufferAff

      Log.debug $ "Successfully downloaded " <> package <> " into a buffer."
      buffer :: Buffer <- Eff.liftEffect $ Buffer.fromArrayBuffer arrayBuffer

      -- Verify size
      archiveSize <- Eff.liftEffect $ Buffer.size buffer
      unless (Int.toNumber archiveSize == expected.bytes) do
        Log.error $ "Archive for " <> package <> " has size " <> show archiveSize <> " but expected " <> show expected.bytes
        Eff.fail $ "Integrity check failed for " <> package <> ": size mismatch"

      -- Verify hash
      archiveHash <- Eff.liftEffect $ Sha256.hashBuffer buffer
      unless (archiveHash == expected.hash) do
        Log.error $ "Archive for " <> package <> " has hash " <> Sha256.print archiveHash <> " but expected " <> Sha256.print expected.hash
        Eff.fail $ "Integrity check failed for " <> package <> ": hash mismatch"

      Log.debug $ "Verified integrity of " <> package
      pure buffer

withRetryListObjects :: forall s. S3.Space -> PackageName -> Eff s String (Array String)
withRetryListObjects s3 name = do
  let package = PackageName.print name
  result <- Iris.fromAff $ withRetry (defaultRetry { retryOnFailure = \attempt _ -> attempt < 3 }) do
    Aff.attempt (S3.listObjects s3 { prefix: package <> "/" })
  case result of
    Cancelled ->
      Eff.fail $ "Failed to list S3 objects for " <> package <> " because the process timed out."
    Failed error ->
      Eff.fail $ "Failed to list S3 objects for " <> package <> " because of an exception: " <> Aff.message error
    Succeeded objects ->
      pure $ map _.key objects
