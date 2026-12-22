module Registry.App.Effect.Log where

import Registry.App.Prelude

import Ansi.Codes (GraphicsParam)
import Data.Formatter.DateTime as Formatter.DateTime
import Dodo (Doc)
import Dodo as Dodo
import Dodo.Ansi as Ansi
import Effect.Aff as Aff
import Effect.Class.Console as Console
import Iris.Effect (class Has, None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.FS.Aff as FS.Aff
import Registry.API.V1 (JobId, LogLevel(..), printLogLevel)
import Registry.App.Iris.Aff as Iris
import Registry.App.SQLite (SQLite)
import Registry.App.SQLite as SQLite
import Registry.Internal.Format as Internal.Format
import Registry.PackageName as PackageName
import Registry.Range as Range
import Registry.Version as Version

class Loggable a where
  toLog :: a -> Doc GraphicsParam

instance Loggable (Doc GraphicsParam) where
  toLog = identity

instance Loggable String where
  toLog = Dodo.text

instance Loggable PackageName where
  toLog = toLog <<< PackageName.print

instance Loggable Version where
  toLog = toLog <<< Version.print

instance Loggable Range where
  toLog = toLog <<< Range.print

newtype Log = Log (forall e. LogLevel -> Doc GraphicsParam -> Eff None e Unit)

instance Semigroup Log where
  append (Log first) (Log second) = Log \level msg -> first level msg *> second level msg

instance Monoid Log where
  mempty = Log \_ _ -> pure unit

log :: forall s e a. Has Log s => Loggable a => LogLevel -> a -> Eff s e Unit
log level message = Eff.call \(Log write) -> write level (toLog message)

debug :: forall s e a. Has Log s => Loggable a => a -> Eff s e Unit
debug = log Debug

info :: forall s e a. Has Log s => Loggable a => a -> Eff s e Unit
info = log Info

warn :: forall s e a. Has Log s => Loggable a => a -> Eff s e Unit
warn = log Warn

notice :: forall s e a. Has Log s => Loggable a => a -> Eff s e Unit
notice = log Notice

error :: forall s e a. Has Log s => Loggable a => a -> Eff s e Unit
error = log Error

terminal :: LogVerbosity -> Log
terminal verbosity = Log \level message -> Eff.liftEffect do
  let
    printed = Dodo.print Ansi.ansiGraphics Dodo.twoSpaces $ case level of
      Debug -> Ansi.foreground Ansi.Blue message
      Info -> message
      Warn -> Ansi.foreground Ansi.Yellow (Dodo.text "[WARNING] ") <> message
      Notice -> Ansi.foreground Ansi.BrightBlue (Dodo.text "[NOTICE] ") <> message
      Error -> Ansi.foreground Ansi.Red (Dodo.text "[ERROR] ") <> message

  case verbosity of
    Quiet -> pure unit
    Normal -> when (level /= Debug) (Console.log printed)
    Verbose -> Console.log printed

file :: FilePath -> Log
file logfile = Log \level message -> Iris.fromAff do
  now <- nowUTC
  let
    time = Formatter.DateTime.format Internal.Format.iso8601DateTime now
    prefix = Dodo.text $ "[" <> time <> " " <> printLogLevel level <> "] "
    formatted = Dodo.print Dodo.plainText Dodo.twoSpaces (prefix <> message <> Dodo.break)
  Aff.attempt (FS.Aff.appendTextFile UTF8 logfile formatted) >>= case _ of
    Left err -> Console.error $ "LOG ERROR: Failed to write to file " <> logfile <> ": " <> Aff.message err
    Right _ -> pure unit

job :: SQLite -> JobId -> Log
job db jobId = Log \level doc -> Eff.liftEffect do
  timestamp <- nowUTC
  let message = Dodo.print Dodo.plainText Dodo.twoSpaces doc
  SQLite.insertLogLine db { timestamp, level, message, jobId }
