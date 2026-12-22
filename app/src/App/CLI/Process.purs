module Registry.App.CLI.Process (run) where

import Registry.App.Prelude

import Effect.Aff as Aff
import Node.Library.Execa (ExecaProcess, ExecaResult)

-- Cancelling getResult only stops the waiter. Reap the child before a retry
-- reuses the checkout or a job finalizer removes its working directory.
run :: Aff ExecaProcess -> Aff ExecaResult
run spawn = Aff.generalBracket start
  { killed: \_ { child, result } -> do
      void $ child.killForced (Aff.Milliseconds 1_000.0)
      void $ Aff.joinFiber result
  , failed: \_ { child } -> void $ child.killForced (Aff.Milliseconds 1_000.0)
  , completed: \_ _ -> pure unit
  }
  (Aff.joinFiber <<< _.result)
  where
  start = do
    child <- spawn
    result <- Aff.forkAff child.getResult
    pure { child, result }
