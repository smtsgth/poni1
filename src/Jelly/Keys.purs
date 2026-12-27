-- | How the game is controlled: which keys and controller buttons do what, and how a held
-- | direction repeats. Keys are named by their `event.code` ("KeyA", "ArrowLeft"), controller
-- | buttons by their number in the browser's standard layout. The help lines and board labels
-- | shown in the game are written in `data/text.json`, so change them along with the keys.
-- | The keys themselves are in `data/keys.json`.
module Jelly.Keys where

-- | What each action is bound to; any one of the listed keys or buttons will do.
type Controls a =
  { left :: Array a, right :: Array a, down :: Array a
  , turnRight :: Array a, turnLeft :: Array a, drop :: Array a
  }

-- ---- keyboard ----

-- | The first of two people at the keyboard (the left side).
foreign import wasdKeys :: Controls String

-- | The second person at the keyboard (the right side).
foreign import arrowKeys :: Controls String

-- | A person alone may use both of those, and these as well.
foreign import loneKeys :: Controls String

-- | The keys that pause the game, and the one that starts it from the setup screen.
foreign import pauseKeys :: Array String

-- | Starts the game from the setup screen.
foreign import startKey :: String

-- ---- game controllers ----

-- | By their button numbers in the standard layout: 0 to 3 are A, B, X and Y, 12 to 15 the
-- | direction buttons up, down, left and right.
foreign import padControls :: Controls Int

-- | The two axes of the left stick, which moves like the direction buttons, and how far it
-- | must be pushed to count.
foreign import stickAxis :: { x :: Int, y :: Int }

-- | How far the stick must be pushed to count (0 to 1).
foreign import stickThreshold :: Number

-- | How many controllers are read.
foreign import padsMax :: Int

-- ---- holding a direction ----

-- | Holding left or right (on a controller or an on-screen button) moves once, again after
-- | `repeatDelayMs`, then every `repeatMs`. (Held keys repeat as the computer is set.)
foreign import repeatDelayMs :: Number

-- | The time between repeats once they have begun.
foreign import repeatMs :: Number

-- ---- the wheel ----

-- | How far the wheel must turn over a menu (CSS pixels) to choose the next item. A notch of a
-- | mouse wheel is usually 100 and moves one item; a touchpad sends many small turns, which add up.
foreign import wheelStep :: Number

-- | How many pixels a line is, for browsers whose wheel counts in lines (such as Firefox).
foreign import wheelLine :: Number
