module Registry.App.Server.Healthcheck (run, report) where

import Registry.App.Prelude

import Control.Parallel as Parallel
import Data.Time.Duration (Milliseconds(..))
import Effect.Aff as Aff
import Effect.Class.Console as Console
import Effect.Ref as Ref
import Fetch as Fetch
import Registry.App.SQLite as SQLite
import Registry.App.Server.Env (ServerEnv)
import Registry.App.Server.Env as Env
import Registry.Foreign.Console as Console.Foreign

-- | Give startup one minute, then wait five minutes after a delivered report.
-- | Failed deliveries retry after one minute, indefinitely.
run :: ServerEnv -> String -> Aff Unit
run env url = Aff.delay (Milliseconds 60_000.0) *> loop
  where
  loop = do
    database <- Aff.attempt $ liftEffect (SQLite.selectNextPublishJob env.db) >>= either (Aff.throwError <<< Aff.error) pure
    executor <- liftEffect $ Ref.read env.executorStatus
    let
      health = case database of
        Left _ -> Left "Database query failed; see server logs"
        Right _ -> case executor of
          Env.Initializing -> Left "Executor initializing"
          Env.Operational -> Right unit
          Env.Paused -> Left "Executor paused after repeated job resets"
          Env.Restarting -> Left "Executor restarting after unexpected exit; see server logs"
    result <- Aff.attempt $ report url health
    case result of
      Left error -> do
        Console.warn "Healthcheck report failed; retrying in one minute:"
        liftEffect $ Console.Foreign.warnError error
        Aff.delay $ Milliseconds 60_000.0
      Right _ -> Aff.delay $ Milliseconds 300_000.0
    loop

-- | Bound requests and use abortable fetch so an unreachable monitoring service
-- | cannot hold up subsequent reports. Only send sanitized operational details.
report :: String -> Either String Unit -> Aff Unit
report url health = do
  result <- Parallel.sequential $ Parallel.parallel (Aff.attempt send) <|> Parallel.parallel timeout
  either Aff.throwError pure result
  where
  send = do
    let
      target = either (const $ url <> "/fail") (const url) health
      body = either identity (const "Database reachable; executor operational (idle or processing jobs)") health
    response <- Fetch.fetch target { method: Fetch.POST, body }
    unless (response.status == 200) $ Aff.throwError $ Aff.error "Healthchecks returned non-200"
    text <- response.text
    unless (text == "OK") $ Aff.throwError $ Aff.error "Healthchecks did not accept the report"
  timeout = do
    Aff.delay $ Milliseconds 10_000.0
    pure $ Left $ Aff.error "Healthcheck request timed out"
