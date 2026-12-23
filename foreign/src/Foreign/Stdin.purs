module Registry.Foreign.Stdin (readText) where

import Effect (Effect)

foreign import readText :: Effect String
