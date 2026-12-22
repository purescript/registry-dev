module Registry.App.Iris.Retry (Failure(..), once, run) where

import Registry.App.Prelude

import Data.Int as Int
import Data.Time.Duration (Milliseconds(..))
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Time as Time

data Failure e = TimedOut | Rejected e

derive instance Eq e => Eq (Failure e)

once :: forall s e a. Milliseconds -> Eff s e a -> Eff s (Failure e) a
once (Milliseconds milliseconds) action = do
  result <- Eff.mapError Rejected $ Time.timeout (Int.floor milliseconds) action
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
