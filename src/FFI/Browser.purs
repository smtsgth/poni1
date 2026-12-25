module FFI.Browser (cssNumber, gamepads, toDataURL, keepAwake, letSleep, today) where

import Prelude (Unit)

import Effect (Effect)
import Foreign (Foreign)
import Graphics.Canvas (CanvasElement)

-- | A number set by the stylesheet as a custom property of the page, such as
-- | `--side-w: 176px` (0 when there is none).
foreign import cssNumber :: String -> Effect Number

-- | navigator.getGamepads(); entries may be null.
foreign import gamepads :: Effect (Array Foreign)

-- | The picture on a canvas as an image address.
foreign import toDataURL :: CanvasElement -> Effect String

-- | Keep the tab from being frozen while it is in the background (practice goes on).
foreign import keepAwake :: Effect Unit

-- | Let the tab be frozen again.
foreign import letSleep :: Effect Unit

-- | Today's date and the time of day, short ("12/25 20:41").
foreign import today :: Effect String
