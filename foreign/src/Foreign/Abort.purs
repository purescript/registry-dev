module Registry.Foreign.Abort (withSignal) where

import Prelude

import Effect.Aff (Aff)
import Effect.Aff as Aff
import Effect.Class (liftEffect)
import JS.Fetch.AbortController (AbortSignal)
import JS.Fetch.AbortController as AbortController

-- Promise cancellation alone detaches the waiter without stopping the request.
withSignal :: forall a. (AbortSignal -> Aff a) -> Aff a
withSignal run = do
  controller <- liftEffect AbortController.new
  Aff.cancelWith (run (AbortController.signal controller)) (Aff.effectCanceler (AbortController.abort controller))
