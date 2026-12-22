module Registry.App.CLI.Process (run, runWithInput) where

import Registry.App.Prelude

import Effect.Aff as Aff
import Node.Library.Execa (ExecaProcess, ExecaResult)

-- Cancelling getResult only stops the waiter. Reap the child before a retry
-- reuses the checkout or a job finalizer removes its working directory.
run :: Aff ExecaProcess -> Aff ExecaResult
run = runWithInput Nothing

runWithInput :: Maybe String -> Aff ExecaProcess -> Aff ExecaResult
runWithInput input spawn = Aff.generalBracket start
  { killed: \_ -> stop
  , failed: \_ -> stop
  , completed: \_ _ -> pure unit
  }
  \{ child, result } -> do
    for_ input \text -> for_ child.stdin \stdin -> stdin.writeUtf8End text
    Aff.joinFiber result
  where
  start = do
    child <- spawn
    result <- Aff.forkAff child.getResult
    pure { child, result }

  stop { child, result } = do
    void $ child.killForced (Aff.Milliseconds 1_000.0)
    void $ Aff.joinFiber result
