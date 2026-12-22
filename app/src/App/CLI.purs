module Registry.App.CLI (run) where

import Registry.App.Prelude

import Effect.Class.Console as Console
import Iris.Effect (None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.Process as Process

run :: Eff None String Unit -> Effect Unit
run = void <<< Eff.launch { onUncaught }
  where
  onUncaught err = do
    Console.error $ "Error: " <> err
    Process.exit' 1
