module Registry.App.Iris.Temp (withTempDir) where

import Registry.App.Prelude

import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Registry.App.Iris.Aff as Iris
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Tmp as Tmp

withTempDir :: forall s e a. (FilePath -> Eff s e a) -> Eff s e a
withTempDir = Eff.bracket (Eff.liftEffect Tmp.mkTmpDir) (Iris.fromAff <<< FS.Extra.remove)
