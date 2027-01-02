-- | The browser calls that the PureScript libraries do not cover (or read wrongly): numbers from
-- | the stylesheet, controllers, a canvas as a picture, keeping practice awake, the date, the wheel.
module FFI.Browser (cssNumber, gamepads, toDataURL, keepAwake, letSleep, today, wheelPixels, reload, framed, hidePage) where

import Prelude (Unit)

import Effect (Effect)
import Foreign (Foreign)
import Graphics.Canvas (CanvasElement)
import Web.UIEvent.WheelEvent (WheelEvent)

-- | A number set by the stylesheet as a custom property of the page, such as
-- | `--side-w: 176px` (0 when there is none).
foreign import cssNumber :: String -> Effect Number

-- | navigator.getGamepads(); entries may be null.
foreign import gamepads :: Effect (Array Foreign)

-- | The picture on a canvas as an image address, kept as exactly as the number says (0 to 1).
foreign import toDataURL :: Number -> CanvasElement -> Effect String

-- | Keep the tab from being frozen while it is in the background (practice goes on).
foreign import keepAwake :: Effect Unit

-- | Let the tab be frozen again.
foreign import letSleep :: Effect Unit

-- | Today's date and the time of day, short ("12/25 20:41").
foreign import today :: Effect String

-- | How far a wheel event turned, in CSS pixels (down is positive); the number is the height of a
-- | line, for browsers that count in lines.
foreign import wheelPixels :: Number -> WheelEvent -> Number

-- | Start the page afresh.
foreign import reload :: Effect Unit

-- | Whether this page is inside a frame, of any origin (a top window that cannot be read counts).
foreign import framed :: Effect Boolean

-- | Hide the whole page, as a framed copy must show nothing.
foreign import hidePage :: Effect Unit
