module Registry.App.Main (main) where

import Registry.App.Prelude

import Effect.Class.Console as Console
import Effect.Exception as Exception
import Iris.Effect (None)
import Iris.Effect.Deferred as Deferred
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Fiber (Exit(..))
import Node.EventEmitter as EventEmitter
import Node.Process as Process
import Registry.App.Iris.Aff as Iris
import Registry.App.Server.Env as Env
import Registry.App.Server.Healthcheck as Healthcheck
import Registry.App.Server.JobExecutor as JobExecutor
import Registry.App.Server.Router as Router

main :: Effect Unit
main = void $ Eff.run server case _ of
  Failed impossible -> absurd impossible
  Died error -> do
    Console.error $ "Registry server failed: " <> Exception.message error
    Process.exit' 1
  Cancelled -> pure unit
  Succeeded _ -> pure unit

server :: Eff None Void Unit
server = do
  env <- Iris.fromAff Env.createServerEnv
  when env.vars.readOnly do
    Eff.liftEffect $ Console.log "READONLY mode enabled: git push, S3 upload, and Pursuit publish are disabled."

  stop <- Deferred.new
  let
    listen = Eff.liftEffect do
      let shutdown = void $ Deferred.completeEffect stop unit
      removeTerm <- Process.process # EventEmitter.on (Process.mkSignalH' "SIGTERM") shutdown
      removeInt <- Process.process # EventEmitter.on (Process.mkSignalH' "SIGINT") shutdown
      pure (removeTerm *> removeInt)
    close stopServing = Eff.liftEffect $ stopServing (Console.log "Shutting down registry server")

  -- Keep both listeners installed until the workers have finished cleaning up.
  Eff.bracket listen Eff.liftEffect \_ -> Eff.supervise do
    case env.vars.resourceEnv.healthchecksUrl of
      Nothing -> Eff.liftEffect $ Console.log "HEALTHCHECKS_URL not set, healthcheck pinging disabled"
      Just url -> void $ Eff.fork (Healthcheck.run env url)
    void $ Eff.fork (JobExecutor.runJobExecutor env)
    Eff.bracket (Eff.liftEffect (Router.runRouter env)) close \_ -> Deferred.await stop
