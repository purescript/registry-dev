module Registry.App.Iris.Temp (withTempDir) where

import Registry.App.Prelude

import Effect.Class.Console as Console
import Effect.Exception as Exception
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Registry.App.Iris.Aff as Iris
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Tmp as Tmp

withTempDir :: forall s e a. (FilePath -> Eff s e a) -> Eff s e a
withTempDir = Eff.bracket (Eff.liftEffect Tmp.mkScopedDir) cleanup
  where
  cleanup dir = Eff.catch (Iris.tryAff $ FS.Extra.remove dir) \error ->
    Eff.liftEffect $ Console.warn $ "Cannot remove " <> dir <> ": " <> Exception.message error
