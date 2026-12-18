-- | Start-up and the frame loop.
module Main (main) where

import Prelude

import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App, draw, newApp, relayout)
import Jelly.Dom as D
import Jelly.Game (advance, build, updSide)
import Jelly.Input (poll, wireKeys, wireTouch)
import Jelly.Music as Music
import Jelly.Backgrounds (setPageLater)
import Jelly.Settings as S
import Jelly.Setup (renderSetup, wireSetup)
import Jelly.SidePanel (wireSidePanel)

frame :: App -> Number -> Effect Unit
frame app now = do
  g <- Ref.read app.g
  let dt = min 50.0 (if g.last == 0.0 then 16.0 else now - g.last)
  Ref.write g { last = now } app.g
  poll app dt
  advance app dt
  -- a paused game is hidden behind its overlay and does not change
  unless g.paused (draw app now)
  -- the side panel numbers need not change every frame
  g2 <- Ref.read app.g
  let side = g2.sideT + dt
  if side > 200.0 then do
    Ref.write g2 { sideT = 0.0 } app.g
    updSide app
  else Ref.write g2 { sideT = side } app.g

main :: Effect Unit
main = do
  set <- S.load
  app <- newApp set
  wireSidePanel app set
  wireSetup app
  wireKeys app
  wireTouch app
  D.onResize do
    relayout app
    g <- Ref.read app.g
    setPageLater g.page
  Music.setMode app.music app.notify set.bgm
  D.every 25 (Music.tick app.music app.notify)
  build app
  renderSetup app
  updSide app
  D.animate (frame app)
