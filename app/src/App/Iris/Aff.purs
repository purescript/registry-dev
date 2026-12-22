module Registry.App.Iris.Aff (fromAff, tryAff, toAff) where

import Registry.App.Prelude

import Effect.Aff as Aff
import Effect.Exception as Exception
import Iris.Effect (None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Fiber (Exit(..))
import Iris.Effect.Fiber as Fiber

-- Aff exceptions remain defects. Only explicit Eff.fail values enter the
-- caller's typed error channel. Wait for finalizers in both directions.
fromAff :: forall s e a. Aff a -> Eff s e a
fromAff action = do
  result <- Eff.async \resume -> do
    fiber <- Aff.runAff (resume <<< Right) action
    pure do
      stopped <- Eff.async \done -> do
        Aff.runAff_ (done <<< Right) (Aff.killFiber (Aff.error "Iris fiber interrupted") fiber)
        pure (pure unit)
      either (Eff.liftEffect <<< Exception.throwException) pure stopped
  either (Eff.liftEffect <<< Exception.throwException) pure result

-- Use only at library boundaries that report expected failures by throwing.
tryAff :: forall s a. Aff a -> Eff s Aff.Error a
tryAff action = fromAff (Aff.attempt action) >>= either Eff.fail pure

toAff :: forall e a. Eff None e a -> Aff (Either e a)
toAff action = Aff.makeAff \resume -> do
  fiber <- Eff.run action case _ of
    Succeeded value -> resume (Right (Right value))
    Failed err -> resume (Right (Left err))
    Died err -> resume (Left err)
    Cancelled -> resume (Left (Aff.error "Iris fiber interrupted"))
  pure $ Aff.Canceler \_ -> Aff.makeAff \done ->
    Aff.effectCanceler <$> Fiber.killFiber fiber (done (Right unit))
