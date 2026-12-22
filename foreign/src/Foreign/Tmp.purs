module Registry.Foreign.Tmp (mkTmpDir, mkScopedDir) where

import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)

foreign import mkTmpDirImpl :: Effect String

-- The caller owns removal. Do not retain a callback until process exit.
foreign import mkScopedDir :: Effect String

mkTmpDir :: forall m. MonadEffect m => m String
mkTmpDir = liftEffect mkTmpDirImpl
