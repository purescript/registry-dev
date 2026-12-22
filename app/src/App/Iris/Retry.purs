module Registry.App.Iris.Retry (Failure(..), timeout, once, run) where

import Registry.App.Prelude

import Data.Int as Int
import Data.Time.Duration (Milliseconds(..))
import Effect.Class.Console as Console
import Effect.Exception as Exception
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Fiber (Exit(..))
import Iris.Effect.Time as Time

data Failure e = TimedOut | Rejected e

derive instance Eq e => Eq (Failure e)

-- Race the waiter, not the worker. A losing fiber's finalizer can die, and
-- Iris rethrows unobserved defects even after a supervised race has ended.
timeout :: forall s e a. Int -> Eff s e a -> Eff s e (Maybe a)
timeout ms action = Eff.bracketExit (Eff.fork (Eff.supervise action)) release \worker -> do
  result <- Time.timeout ms (Eff.await worker)
  traverse Eff.fromExit result
  where
  release worker exit = case exit of
    Succeeded Nothing -> stop worker Exception.throwException
    Cancelled -> stop worker (Console.error <<< Exception.message)
    _ -> pure unit

  stop worker onDefect = do
    Eff.kill worker
    Eff.await worker >>= case _ of
      Died error -> Eff.liftEffect $ onDefect error
      _ -> pure unit

once :: forall s e a. Milliseconds -> Eff s e a -> Eff s (Failure e) a
once (Milliseconds milliseconds) action = do
  result <- Eff.mapError Rejected $ timeout (Int.floor milliseconds) action
  maybe (Eff.fail TimedOut) pure result

-- Keep the deadline fixed. Only the wait between attempts doubles. External
-- cancellation and defects bypass the typed error handler entirely.
run :: forall s e a. Milliseconds -> (Int -> Failure e -> Boolean) -> Eff s e a -> Eff s (Failure e) a
run milliseconds retryable action = go 1 250
  where
  go attempt delay = Eff.catch (once milliseconds action) \failure ->
    if attempt <= 3 && retryable attempt failure then do
      Time.sleep delay
      go (attempt + 1) (delay * 2)
    else Eff.fail failure
