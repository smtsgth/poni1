module FFI.Browser (gamepads) where

import Effect (Effect)
import Foreign (Foreign)

-- | navigator.getGamepads(); entries may be null.
foreign import gamepads :: Effect (Array Foreign)
