-- | How the game is controlled: which keys and controller buttons do what, and how a held
-- | direction repeats. Keys are named by their `event.code` ("KeyA", "ArrowLeft"), controller
-- | buttons by their number in the browser's standard layout. The help lines and board labels
-- | shown in the game are written in `Jelly.Players`, so change them along with the keys.
module Jelly.Keys where

-- | What each action is bound to; any one of the listed keys or buttons will do.
type Controls a =
  { left :: Array a, right :: Array a, down :: Array a
  , turnRight :: Array a, turnLeft :: Array a, drop :: Array a
  }

-- ---- keyboard ----

-- | The first of two people at the keyboard (the left side).
wasdKeys :: Controls String
wasdKeys =
  { left: [ "KeyA" ], right: [ "KeyD" ], down: [ "KeyS" ]
  , turnRight: [ "KeyW" ], turnLeft: [ "KeyQ" ], drop: [ "Space" ]
  }

-- | The second person at the keyboard (the right side).
arrowKeys :: Controls String
arrowKeys =
  { left: [ "ArrowLeft" ], right: [ "ArrowRight" ], down: [ "ArrowDown" ]
  , turnRight: [ "ArrowUp" ], turnLeft: [ "Period", "Slash" ], drop: [ "Enter", "NumpadEnter" ]
  }

-- | A person alone may use both of those, and these as well.
loneKeys :: Controls String
loneKeys = { left: [], right: [], down: [], turnRight: [ "KeyX" ], turnLeft: [ "KeyZ" ], drop: [] }

-- | The keys that pause the game, and the one that starts it from the setup screen.
pauseKeys :: Array String
pauseKeys = [ "KeyP", "Escape" ]

startKey :: String
startKey = "Enter"

-- ---- game controllers ----

-- | Button numbers in the standard layout.
padButton :: { a :: Int, b :: Int, x :: Int, y :: Int, up :: Int, down :: Int, left :: Int, right :: Int }
padButton = { a: 0, b: 1, x: 2, y: 3, up: 12, down: 13, left: 14, right: 15 }

padControls :: Controls Int
padControls =
  { left: [ padButton.left ], right: [ padButton.right ], down: [ padButton.down ]
  , turnRight: [ padButton.a ], turnLeft: [ padButton.b, padButton.x ], drop: [ padButton.up, padButton.y ]
  }

-- | The two axes of the left stick, which moves like the direction buttons, and how far it
-- | must be pushed to count.
stickAxis :: { x :: Int, y :: Int }
stickAxis = { x: 0, y: 1 }

stickThreshold :: Number
stickThreshold = 0.5

-- | How many controllers are read.
padsMax :: Int
padsMax = 2

-- ---- holding a direction ----

-- | Holding left or right (on a controller or an on-screen button) moves once, again after
-- | `repeatDelayMs`, then every `repeatMs`. (Held keys repeat as the computer is set.)
repeatDelayMs :: Number
repeatDelayMs = 200.0

repeatMs :: Number
repeatMs = 70.0
