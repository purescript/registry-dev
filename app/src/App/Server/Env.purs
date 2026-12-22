module Registry.App.Server.Env where

import Registry.App.Prelude hiding ((/))

import Data.Formatter.DateTime as Formatter.DateTime
import Data.String as String
import Effect.Ref as Ref
import Iris.Effect (type (&), None)
import Iris.Effect.Assembly (Assembly)
import Iris.Effect.Assembly as Assembly
import Iris.Effect.Eff as Eff
import Node.Path as Path
import Registry.API.V1 (JobId)
import Registry.App.API (CompilerCache(..), PublishServices, PursGraphCache(..))
import Registry.App.CLI.Git as Git
import Registry.App.Effect.Cache as Cache
import Registry.App.Effect.Db (Db)
import Registry.App.Effect.Db as Db
import Registry.App.Effect.Env (ResourceEnv)
import Registry.App.Effect.Env as Env
import Registry.App.Effect.GitHub (GitHub)
import Registry.App.Effect.GitHub as GitHub
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.Effect.PackageSets (PackageSets)
import Registry.App.Effect.PackageSets as PackageSets
import Registry.App.Effect.Pursuit as Pursuit
import Registry.App.Effect.Registry as Registry
import Registry.App.Effect.Source as Source
import Registry.App.Effect.Storage as Storage
import Registry.App.SQLite (SQLite)
import Registry.App.SQLite as SQLite
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Octokit (GitHubToken, Octokit)
import Registry.Foreign.Octokit as Octokit
import Registry.Internal.Format as Internal.Format

type ServerEnvVars =
  { token :: GitHubToken
  , publicKey :: String
  , spacesKey :: String
  , spacesSecret :: String
  , resourceEnv :: ResourceEnv
  , readOnly :: Boolean
  }

readServerEnvVars :: Aff ServerEnvVars
readServerEnvVars = do
  Env.loadEnvFile ".temp/local-server/.env.local"
  Env.loadEnvFile ".env"
  token <- Env.lookupRequired Env.pacchettibottiToken
  publicKey <- Env.lookupRequired Env.pacchettibottiED25519Pub
  spacesKey <- Env.lookupRequired Env.spacesKey
  spacesSecret <- Env.lookupRequired Env.spacesSecret
  resourceEnv <- Env.lookupResourceEnv
  isReadOnly <- Env.lookupWithDefault Env.readOnly false
  pure { token, publicKey, spacesKey, spacesSecret, resourceEnv, readOnly: isReadOnly }

data ExecutorStatus = Initializing | Operational | Paused | Restarting

type ServerEnv =
  { cacheDir :: FilePath
  , logsDir :: FilePath
  , githubCacheRef :: GitHub.CacheRef
  , registryCacheRef :: Registry.CacheRef
  , octokit :: Octokit
  , vars :: ServerEnvVars
  , debouncer :: Registry.Debouncer
  , db :: SQLite
  , executorStatus :: Ref ExecutorStatus
  }

createServerEnv :: Aff ServerEnv
createServerEnv = do
  vars <- readServerEnvVars

  let cacheDir = Path.concat [ scratchDir, ".cache" ]
  let logsDir = Path.concat [ scratchDir, "logs" ]
  for_ [ cacheDir, logsDir ] FS.Extra.ensureDirectory

  githubCacheRef <- GitHub.newCacheRef
  registryCacheRef <- Registry.newCacheRef

  octokit <- Octokit.newOctokit vars.token vars.resourceEnv.githubApiUrl
  debouncer <- Registry.newDebouncer
  executorStatus <- liftEffect $ Ref.new Initializing

  db <- liftEffect $ SQLite.connect
    { database: vars.resourceEnv.databaseUrl.path
    , logger: mempty
    }

  pure
    { debouncer
    , githubCacheRef
    , registryCacheRef
    , cacheDir
    , logsDir
    , vars
    , octokit
    , db
    , executorStatus
    }

type ServerServices = PublishServices & Db & GitHub & PackageSets

logger :: ServerEnv -> Maybe JobId -> Effect Log
logger env jobId = do
  today <- nowUTC
  let logFile = String.take 10 (Formatter.DateTime.format Internal.Format.iso8601Date today) <> ".log"
  let logPath = Path.concat [ env.logsDir, logFile ]
  pure $ Log.terminal Verbose <> Log.file logPath <> maybe mempty (Log.job env.db) jobId

-- Build services after choosing the job so captured logs and commits agree.
services :: ServerEnv -> Maybe JobId -> Assembly None String ServerServices
services env jobId = do
  let
    { githubApiUrl, pursuitApiUrl, s3ApiUrl, s3BucketUrl } = env.vars.resourceEnv
    cache = env.cacheDir
    writeMode
      | env.vars.readOnly = Registry.ReadOnly
      | otherwise = Registry.CommitAs (Git.pacchettibottiCommitter env.vars.token)
    registryEnv =
      { jobId
      , repos: Registry.defaultRepos
      , pull: Git.ForceClean
      , write: writeMode
      , workdir: scratchDir
      , debouncer: env.debouncer
      , cacheRef: env.registryCacheRef
      }
    s3 = { key: env.vars.spacesKey, secret: env.vars.spacesSecret }
  Assembly.do
    Assembly.service (Eff.liftEffect (logger env jobId))
    Assembly.provide (Db.live env.db)
    Assembly.service (CompilerCache <$> Cache.fs cache)
    Assembly.service (PursGraphCache <$> Cache.fs cache)
    Assembly.service (GitHub.live { octokit: env.octokit, cache, ref: env.githubCacheRef, githubApiUrl })
    Assembly.service (Registry.liveRead registryEnv)
    Assembly.service (Registry.liveWrite registryEnv)
    Assembly.service Source.live
    Assembly.service (if env.vars.readOnly then pure Pursuit.readOnly else Pursuit.live env.vars.token pursuitApiUrl)
    Assembly.service (if env.vars.readOnly then Storage.readOnly { cache, s3ApiUrl } else Storage.live { s3, cache, s3ApiUrl, s3BucketUrl })
    Assembly.service (Storage.downloads <$> Eff.service @Storage.Storage)
    Assembly.service (PackageSets.live scratchDir)
