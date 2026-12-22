-- | Script for verifying that the registry and registry-index repos match each other and S3
-- | (or locally cached tarballs with --local)
module Registry.Scripts.VerifyIntegrity where

import Registry.App.Prelude

import ArgParse.Basic (ArgParser)
import ArgParse.Basic as Arg
import Control.Apply (lift2)
import Data.Array as Array
import Data.Either (isLeft)
import Data.Foldable (class Foldable, foldM, intercalate)
import Data.Formatter.DateTime as Formatter.DateTime
import Data.Map as Map
import Data.Set as Set
import Data.String as String
import Effect.Aff as Aff
import Effect.Class.Console (log)
import Effect.Class.Console as Console
import Iris.Effect (class Has, type (&))
import Iris.Effect.Assembly as Assembly
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.FS.Aff as FS.Aff
import Node.FS.Stats as Stats
import Node.Path as Path
import Node.Process as Process
import Registry.App.CLI.Git as Git
import Registry.App.Effect.Env as Env
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Effect.Registry (RegistryRead)
import Registry.App.Effect.Registry as Registry
import Registry.App.Effect.Storage as Storage
import Registry.App.Iris.Aff as Iris
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Internal.Format as Internal.Format
import Registry.ManifestIndex as ManifestIndex
import Registry.PackageName as PackageName
import Registry.Sha256 as Sha256
import Registry.Version as Version

parser :: ArgParser Boolean
parser = Arg.flag [ "--local" ] "Verify against local cache in scratch/ instead of S3" # Arg.boolean # Arg.default false

main :: Effect Unit
main = launchAff_ do
  args <- Array.drop 2 <$> liftEffect Process.argv
  let description = "A script for verifying that the registry and registry-index repos match each other and S3 (or local cache with --local)."
  localMode <- case Arg.parseArgs "verify-integrity" description parser args of
    Left err -> Console.log (Arg.printArgError err) *> liftEffect (Process.exit' 1)
    Right command -> pure command

  -- Environment
  _ <- Env.loadEnvFile ".env"

  -- Caching
  let cache = Path.concat [ scratchDir, ".cache" ]
  FS.Extra.ensureDirectory cache
  registryCacheRef <- Registry.newCacheRef

  -- Registry
  debouncer <- Registry.newDebouncer
  let
    registryEnv :: Registry.RegistryEnv
    registryEnv =
      { jobId: Nothing
      , write: Registry.ReadOnly
      , pull: Git.Autostash
      , repos: Registry.defaultRepos
      , workdir: scratchDir
      , debouncer
      , cacheRef: registryCacheRef
      }

  -- Logging
  now <- nowUTC
  let logDir = Path.concat [ scratchDir, "logs" ]
  FS.Extra.ensureDirectory logDir
  let logFile = "verify-" <> String.take 19 (Formatter.DateTime.format Internal.Format.iso8601DateTime now) <> ".log"
  let logPath = Path.concat [ logDir, logFile ]
  log $ "Logs available at " <> logPath

  let
    services = Assembly.closed Assembly.do
      Assembly.provide (Log.terminal Normal <> Log.file logPath)
      Assembly.service (Registry.liveRead registryEnv)

  result <-
    if localMode then
      Iris.toAff $ Assembly.run services $ verifyPackages " (local mode)" (verifyPackageLocal cache)
    else do
      { s3ApiUrl, s3BucketUrl } <- Env.lookupResourceEnv
      s3 <- lift2 { key: _, secret: _ } (Env.lookupRequired Env.spacesKey) (Env.lookupRequired Env.spacesSecret)
      let
        remoteServices = Assembly.closed Assembly.do
          services
          Assembly.service (Storage.live { s3, cache, s3ApiUrl, s3BucketUrl })
      Iris.toAff $ Assembly.run remoteServices $ verifyPackages "" \metadata manifests name -> do
        published <- Storage.query name
        verifyPackage metadata manifests published name

  case result of
    Left err -> Console.log err *> liftEffect (Process.exit' 1)
    Right success -> unless success $ liftEffect (Process.exit' 1)

verifyPackages
  :: forall s
   . Has (RegistryRead & Log) s
  => String
  -> (Map PackageName Metadata -> ManifestIndex -> PackageName -> Eff s String Unit)
  -> Eff s String Boolean
verifyPackages modeLabel verify = do
  allMetadata <- Registry.readAllMetadata
  allManifests <- Registry.readAllManifests
  let
    packages = Array.fromFoldable
      $ Map.keys allMetadata
      <> Map.keys (ManifestIndex.toMap allManifests)
  Log.info $ "Verifying " <> show (Array.length packages) <> " packages" <> modeLabel

  results <- for packages \name -> do
    result <- Eff.attempt $ verify allMetadata allManifests name
    result <$ case result of
      Left err -> Log.error $ "Failed to verify " <> PackageName.print name <> ": " <> err
      Right _ -> Log.info $ "Verified " <> PackageName.print name

  Log.info "Finished."
  pure $ not $ any isLeft results

intercalateMap :: forall f a d. Monoid d => Foldable f => d -> (a -> d) -> f a -> d
intercalateMap s f = intercalate s <<< map f <<< Array.fromFoldable

setOf :: forall f a. Foldable f => (a -> String) -> f a -> String
setOf f vs = "{" <> intercalateMap "," f vs <> "}"

dblDiff :: forall k. Ord k => Set k -> Set k -> Maybe { left :: Set k, right :: Set k }
dblDiff a b | a == b = Nothing
dblDiff a b = Just { left: Set.difference a b, right: Set.difference b a }

printDblDiff :: forall k. (k -> String) -> { left :: String, right :: String } -> { left :: Set k, right :: Set k } -> String
printDblDiff f names { left, right } = intercalate ", " $ join
  [ if Set.isEmpty right then mempty
    else
      [ names.left <> " missing " <> setOf f right ]
  , if Set.isEmpty left then mempty
    else
      [ names.right <> " missing " <> setOf f left ]
  ]

-- | Check that the metadata (from the registry repo), manifests (from
-- | registry-index) and S3 storage all agree on what versions of the package
-- | have been published. We have read the metadata and manifests from disk
-- | above and queried S3 as well. We don't download and verify the hashes of
-- | those resources match what is in the metadata and the manifests match,
-- | but we could ...
-- |
-- | If there is a discrepancy, we will take the metadata to be the source of
-- | truth, as the registry-index is just a cache of manifests that exist in
-- | the tarballs.
verifyPackage :: forall s. Has Log s => Map PackageName Metadata -> ManifestIndex -> Set Version -> PackageName -> Eff s String Unit
verifyPackage allMetadata allManifests publishedS3 name = do
  let formatted = PackageName.print name
  Log.info $ "Checking versions for " <> formatted
  metadataVersions <- case Map.lookup name allMetadata of
    Nothing -> Eff.fail $ "Missing metadata for " <> formatted
    Just (Metadata { published }) -> pure $ Map.keys published
  manifestVersions <- case Map.lookup name $ ManifestIndex.toMap allManifests of
    Nothing ->
      if Set.isEmpty metadataVersions then pure Set.empty
      else Eff.fail $ "Missing manifests for " <> formatted
    Just manifests -> pure $ Map.keys manifests

  for_ (dblDiff metadataVersions manifestVersions) \diff -> do
    Eff.fail $ printDblDiff Version.print { left: "metadata", right: "manifests" } diff
  let versions = Set.intersection metadataVersions manifestVersions
  for_ (dblDiff publishedS3 versions) \diff -> do
    Eff.fail $ printDblDiff Version.print { left: "S3", right: "manifests/metadata" } diff
  pure unit

-- | Verify a package using local cache instead of S3. Checks that:
-- | 1. The list of package versions in metadata matches the manifest index
-- | 2. Each cached tarball exists and has the correct size (bytes)
-- | 3. Each cached tarball has the correct hash
verifyPackageLocal :: forall s. Has Log s => FilePath -> Map PackageName Metadata -> ManifestIndex -> PackageName -> Eff s String Unit
verifyPackageLocal cacheDir allMetadata allManifests name = do
  let formatted = PackageName.print name
  Log.info $ "Checking versions for " <> formatted <> " (local mode)"

  Metadata { published } <- case Map.lookup name allMetadata of
    Nothing -> Eff.fail $ "Missing metadata for " <> formatted
    Just m -> pure m

  let metadataVersions = Map.keys published

  manifestVersions <- case Map.lookup name $ ManifestIndex.toMap allManifests of
    Nothing ->
      if Set.isEmpty metadataVersions then pure Set.empty
      else Eff.fail $ "Missing manifests for " <> formatted
    Just manifests -> pure $ Map.keys manifests

  for_ (dblDiff metadataVersions manifestVersions) \diff -> do
    Eff.fail $ printDblDiff Version.print { left: "metadata", right: "manifests" } diff

  -- Collect cached tarball versions
  let versions = Array.fromFoldable metadataVersions
  cachedVersions <- Iris.fromAff $ foldM (collectCached name) Set.empty versions

  for_ (dblDiff metadataVersions cachedVersions) \diff -> do
    Eff.fail $ printDblDiff Version.print { left: "metadata", right: "cache" } diff

  -- Verify integrity of each cached tarball
  for_ versions \version -> do
    let
      tarballPath = Path.concat [ cacheDir, PackageName.print name <> "-" <> Version.print version ]
      pkgVersion = formatPackageVersion name version

    case Map.lookup version published of
      Nothing -> Eff.fail $ "Version " <> Version.print version <> " not in metadata for " <> formatted
      Just { bytes: expectedBytes, hash: expectedHash } -> do
        -- Check file size
        stats <- Iris.fromAff $ FS.Aff.stat tarballPath
        let actualBytes = Stats.size stats
        unless (actualBytes == expectedBytes) do
          Eff.fail $ "Size mismatch for " <> pkgVersion <> ": expected " <> show expectedBytes <> " bytes, got " <> show actualBytes

        -- Check hash
        actualHash <- Iris.fromAff $ Sha256.hashFile tarballPath
        unless (actualHash == expectedHash) do
          Eff.fail $ "Hash mismatch for " <> pkgVersion <> ": expected " <> Sha256.print expectedHash <> ", got " <> Sha256.print actualHash

        Log.debug $ "Verified integrity: " <> pkgVersion
  where
  collectCached :: PackageName -> Set Version -> Version -> Aff (Set Version)
  collectCached pkgName acc version = do
    let tarballPath = Path.concat [ cacheDir, PackageName.print pkgName <> "-" <> Version.print version ]
    result <- Aff.attempt $ FS.Aff.stat tarballPath
    pure $ case result of
      Left _ -> acc
      Right _ -> Set.insert version acc
