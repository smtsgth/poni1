-- | Start-up and the frame loop.
-- |
-- | `main` (unless the page is framed) loads the saved settings, builds the app state, connects every control, starts the
-- | music scheduler (every `SoundMix.tickMs`) and the animation loop. Each frame (`frame`) does, in
-- | order: read controllers, advance the game by the elapsed time (at most `maxFrameMs`, so a
-- | stalled tab does not make a huge jump), draw (not while paused), and let the
-- | settings and the side panel show what has changed (`App.refresh`).
module Main (main) where

import Prelude

import Effect (Effect)
import Effect.Ref as Ref
import Data.Number (floor)
import FFI.Browser as Browser
import Jelly.App (App, draw, newApp, refresh, relayout)
import Jelly.Backgrounds (setPageLater)
import Jelly.Brains (rereadSlots)
import Jelly.Dom as D
import Jelly.Game (advance, build)
import Jelly.Input (poll, wireKeys, wireTouch)
import Jelly.Look (firstFrameMs, maxFrameMs, partsEveryMs)
import Jelly.Music as Music
import Jelly.Settings as Settings
import Jelly.Setup (wireControls)
import Jelly.SoundMix (tickMs)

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
  -- the settings are hidden during a game, and the side panel need not follow every frame
  let turn t = floor (t / partsEveryMs)
  when (not g.running || g.paused || turn now /= turn g.last) (refresh app)

-- | A framed copy (inside a frame of any origin, or one whose top cannot be read) shows nothing
-- | and starts no game, so that a page laid over it cannot reach its controls.
main :: Effect Unit
main = do
  framed <- Browser.framed
  if framed then Browser.hidePage else startGame

-- | Read what is stored (under the names of now), connect the controls, set out the boards and start the frames. The game
-- | itself starts with the button on the setup screen.
startGame :: Effect Unit
startGame = do
  D.adoptStore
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
  D.every tickMs (Music.tick app.music)
  build app
  refresh app
  D.animate (frame app)
