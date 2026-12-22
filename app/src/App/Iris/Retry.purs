module Registry.App.Iris.Retry (Failure(..), once, run) where

import Registry.App.Prelude

import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Time as Time

data Failure e = TimedOut | Rejected e

derive instance Eq e => Eq (Failure e)

once :: forall s e a. Int -> Eff s e a -> Eff s (Failure e) a
once milliseconds action = do
  result <- Eff.mapError Rejected $ Time.timeout milliseconds action
  maybe (Eff.fail TimedOut) pure result

-- Keep the deadline fixed. Only the wait between attempts doubles. External
-- cancellation and defects bypass the typed error handler entirely.
run :: forall s e a. Int -> (Int -> Failure e -> Boolean) -> Eff s e a -> Eff s (Failure e) a
run milliseconds retryable action = go 1 250
  where
  go attempt delay = Eff.catch (once milliseconds action) \failure ->
    if attempt <= 3 && retryable attempt failure then do
      Time.sleep delay
      go (attempt + 1) (delay * 2)
    else Eff.fail failure
