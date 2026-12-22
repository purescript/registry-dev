module Registry.Scripts.CLI (run, githubEnv, registryEnv) where

import Registry.App.Prelude

import ArgParse.Basic (ArgParser)
import ArgParse.Basic as Arg
import Data.Array as Array
import Effect.Class.Console as Console
import Iris.Effect (None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.Path as Path
import Node.Process as Process
import Registry.App.CLI as CLI
import Registry.App.CLI.Git as Git
import Registry.App.Effect.Env as Env
import Registry.App.Effect.GitHub as GitHub
import Registry.App.Effect.Registry as Registry
import Registry.App.Iris.Aff as Iris
import Registry.Foreign.Octokit as Octokit

run :: forall a. String -> String -> ArgParser a -> (a -> Eff None String Unit) -> Effect Unit
run name description parser command = CLI.run do
  args <- Array.drop 2 <$> Eff.liftEffect Process.argv
  case Arg.parseArgs name description parser args of
    Left err -> Eff.liftEffect $ Console.log (Arg.printArgError err) *> Process.exit' 1
    Right options -> do
      Iris.fromAff $ Env.loadEnvFile ".env"
      command options

registryEnv :: Effect Registry.RegistryEnv
registryEnv = do
  cacheRef <- Registry.newCacheRef
  debouncer <- Registry.newDebouncer
  pure
    { jobId: Nothing
    , pull: Git.Autostash
    , write: Registry.ReadOnly
    , repos: Registry.defaultRepos
    , workdir: scratchDir
    , debouncer
    , cacheRef
    }

githubEnv :: URL -> Effect GitHub.GitHubEnv
githubEnv githubApiUrl = do
  token <- Env.lookupRequired Env.githubToken
  ref <- GitHub.newCacheRef
  octokit <- Octokit.newOctokit token githubApiUrl
  pure { octokit, cache: Path.concat [ scratchDir, ".cache" ], ref, githubApiUrl }
