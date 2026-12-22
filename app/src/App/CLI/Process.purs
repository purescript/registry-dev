module Registry.App.CLI.Process (run, runWithInput) where

import Registry.App.Prelude

import Control.Parallel as Parallel
import Effect.Aff as Aff
import Node.Library.Execa (ExecaResult)
import Node.Library.Execa as Execa
import Node.Process as Node
import Node.UnsafeChildProcess.Safe as ChildProcess
import Registry.Foreign.ProcessGroup as ProcessGroup

-- Cancelling getResult only stops the waiter. Reap the child before a retry
-- reuses the checkout or a job finalizer removes its working directory.
run :: String -> Array String -> Maybe FilePath -> Aff ExecaResult
run = runWithInput Nothing

runWithInput :: Maybe String -> String -> Array String -> Maybe FilePath -> Aff ExecaResult
runWithInput input command args cwd = Aff.generalBracket start
  { killed: \_ -> stop
  , failed: \_ -> stop
  , completed: \_ _ -> pure unit
  }
  \{ child, result } -> do
    for_ input \text -> for_ child.stdin \stdin -> stdin.writeUtf8End text
    Aff.joinFiber result
  where
  -- On POSIX, detached starts a new process group with the child's PID.
  ownGroup = Node.platformStr == "linux" || Node.platformStr == "darwin"
  grace = Aff.Milliseconds 1_000.0

  start = do
    child <- Execa.execa command args (_ { cwd = cwd, detached = Just ownGroup })
    result <- Aff.forkAff child.getResult
    pure { child, result }

  stop { child, result } = do
    pid <- liftEffect $ ChildProcess.pid child.childProcess
    case pid of
      Nothing -> pure unit
      Just leader | ownGroup -> do
        -- Descendants can keep the pipes open even after the leader exits.
        let signal = liftEffect <<< ProcessGroup.signal (unwrap leader)
        sent <- signal "SIGTERM"
        when sent do
          Parallel.parOneOf [ Aff.delay grace, void $ Aff.attempt $ Aff.joinFiber result ]
          -- Also stop survivors that closed their pipes during the grace period.
          void $ signal "SIGKILL"
      Just _ -> void $ child.killForced grace
    void $ Aff.joinFiber result
