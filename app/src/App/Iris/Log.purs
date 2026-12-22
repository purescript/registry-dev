module Registry.App.Iris.Log where

import Registry.App.Prelude

import Ansi.Codes (GraphicsParam)
import Dodo (Doc)
import Iris.Effect (class Has, None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Registry.API.V1 (LogLevel(..))
import Registry.App.Effect.Log (class Loggable)
import Registry.App.Effect.Log as Log

newtype Log = Log (forall e. LogLevel -> Doc GraphicsParam -> Eff None e Unit)

terminal :: LogVerbosity -> Log
terminal verbosity = Log \level message -> Eff.liftEffect $ Log.writeTerminal verbosity level message

log :: forall s e a. Has Log s => Loggable a => LogLevel -> a -> Eff s e Unit
log level message = Eff.call \(Log write) -> write level (Log.toLog message)

info :: forall s e a. Has Log s => Loggable a => a -> Eff s e Unit
info = log Info

warn :: forall s e a. Has Log s => Loggable a => a -> Eff s e Unit
warn = log Warn

error :: forall s e a. Has Log s => Loggable a => a -> Eff s e Unit
error = log Error
