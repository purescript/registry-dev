module Registry.App.Server.Healthcheck (run, report) where

import Registry.App.Prelude

import Effect.Aff as Aff
import Effect.Class.Console as Console
import Effect.Exception as Exception
import Effect.Ref as Ref
import Fetch as Fetch
import Iris.Effect (None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Time as Time
import Registry.App.Iris.Aff as Iris
import Registry.App.SQLite as SQLite
import Registry.App.Server.Env (ServerEnv)
import Registry.App.Server.Env as Env
import Registry.Foreign.Console as Console.Foreign

-- | Give startup one minute, then wait five minutes after a delivered report.
-- | Failed deliveries retry after one minute, indefinitely.
run :: ServerEnv -> String -> Eff None Void Unit
run env url = Time.sleep 60_000 *> loop
  where
  loop = do
    database <- Eff.liftEffect $ Exception.try (SQLite.selectNextPublishJob env.db)
    executor <- Eff.liftEffect $ Ref.read env.executorStatus
    let
      health = case database of
        Right (Right _) -> case executor of
          Env.Initializing -> Left "Executor initializing"
          Env.Operational -> Right unit
          Env.Paused -> Left "Executor paused after repeated job resets"
          Env.Restarting -> Left "Executor restarting after unexpected exit; see server logs"
        _ -> Left "Database query failed; see server logs"
    Eff.attempt (report url health) >>= case _ of
      Left error -> do
        Eff.liftEffect do
          Console.warn "Healthcheck report failed; retrying in one minute:"
          Console.Foreign.warnError error
        Time.sleep 60_000
      Right _ -> Time.sleep 300_000
    loop

-- | Bound requests and use abortable fetch so an unreachable monitoring service
-- | cannot hold up subsequent reports. Only send sanitized operational details.
report :: String -> Either String Unit -> Eff None Aff.Error Unit
report url health = do
  Time.timeout 10_000 (Iris.fromAff (Aff.attempt send)) >>= case _ of
    Nothing -> Eff.fail $ Aff.error "Healthcheck request timed out"
    Just result -> either Eff.fail pure result
  where
  send = do
    let
      target = either (const $ url <> "/fail") (const url) health
      body = either identity (const "Database reachable; executor operational (idle or processing jobs)") health
    response <- Fetch.fetch target { method: Fetch.POST, body }
    unless (response.status == 200) $ Aff.throwError $ Aff.error "Healthchecks returned non-200"
    text <- response.text
    unless (text == "OK") $ Aff.throwError $ Aff.error "Healthchecks did not accept the report"
