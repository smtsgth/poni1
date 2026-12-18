module FFI.Browser (gamepads, toDataURL) where

import Effect (Effect)
import Foreign (Foreign)
import Graphics.Canvas (CanvasElement)

-- | navigator.getGamepads(); entries may be null.
foreign import gamepads :: Effect (Array Foreign)

-- | The picture on a canvas as an image address.
foreign import toDataURL :: CanvasElement -> Effect String
