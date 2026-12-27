-- | Start-up and the frame loop.
-- |
-- | `main` loads the saved settings, builds the app state, connects every control, starts the
-- | music scheduler (every `Music.tickMs`) and the animation loop. Each frame (`frame`) does, in
-- | order: read controllers, advance the game by the elapsed time (at most `maxFrameMs`, so a
-- | stalled tab does not make a huge jump), draw (not while paused), let the
-- | settings show what has changed (`App.refresh`) and, every `sidePanelEveryMs`, write the side
-- | panel's numbers.
module Main (main) where

import Prelude

import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App, draw, newApp, refresh, relayout)
import Jelly.Backgrounds (setPageLater)
import Jelly.Brains (rereadSlots)
import Jelly.Dom as D
import Jelly.Game (advance, build, updSide)
import Jelly.Input (poll, wireKeys, wireTouch)
import Jelly.Music as Music
import Jelly.Settings as Settings
import Jelly.Setup (wireControls)

-- | The longest step one frame may take (ms), and the step taken for the first one.
maxFrameMs :: Number
maxFrameMs = 50.0

-- | The first frame has no frame before it to measure from: it counts as one of a 60 Hz screen.
firstFrameMs :: Number
firstFrameMs = 16.0

-- | How often the numbers in the side panel are written again.
sidePanelEveryMs :: Number
sidePanelEveryMs = 200.0

-- | One animation frame at browser time `now` (ms).
frame :: App -> Number -> Effect Unit
frame app now = do
  g <- Ref.read app.g
  let dt = min maxFrameMs (if g.last == 0.0 then firstFrameMs else now - g.last)
  Ref.write g { last = now } app.g
  poll app dt
  advance app dt
  -- a paused game is hidden behind its overlay and does not change
  unless g.paused (draw app now)
  refresh app
  -- the side panel numbers need not change every frame
  g2 <- Ref.read app.g
  let side = g2.sideT + dt
  if side > sidePanelEveryMs then do
    Ref.write g2 { sideT = 0.0 } app.g
    updSide app
  else Ref.write g2 { sideT = side } app.g

-- | Read what is stored, connect the controls, set out the boards and start the frames. The game
-- | itself starts with the button on the setup screen.
main :: Effect Unit
main = do
  set <- Settings.load
  app <- newApp set
  wireControls app set
  wireKeys app
  wireTouch app
  D.onResize do
    relayout app
    g <- Ref.read app.g
    setPageLater g.page
  -- another tab of the game has stored something: it may have been weights
  D.onWindow "storage" (const rereadSlots)
  Music.setMode app.music set.bgm
  D.every Music.tickMs (Music.tick app.music)
  build app
  refresh app
  updSide app
  D.animate (frame app)
