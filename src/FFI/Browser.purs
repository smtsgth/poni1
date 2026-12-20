module FFI.Browser (gamepads, toDataURL, keepAwake, letSleep) where

import Prelude (Unit)

import Effect (Effect)
import Foreign (Foreign)
import Graphics.Canvas (CanvasElement)

-- | navigator.getGamepads(); entries may be null.
foreign import gamepads :: Effect (Array Foreign)

-- | The picture on a canvas as an image address.
foreign import toDataURL :: CanvasElement -> Effect String

-- | Keep the tab from being frozen while it is in the background (practice goes on).
foreign import keepAwake :: Effect Unit

-- | Let the tab be frozen again.
foreign import letSleep :: Effect Unit
