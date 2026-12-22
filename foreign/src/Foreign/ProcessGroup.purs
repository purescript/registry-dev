module Registry.Foreign.ProcessGroup (signal) where

import Effect (Effect)

-- Returns false if the group has already exited.
foreign import signal :: Int -> String -> Effect Boolean
