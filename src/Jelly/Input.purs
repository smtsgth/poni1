-- | Keyboard, game controllers and the on-screen touch buttons.
-- |
-- | All three end in `Game.doInput app board action repeat`. Keys come as events
-- | (`wireKeys`); controllers are read once a frame (`poll`), because the browser has no
-- | button events for them; touch buttons start a hold (`wireTouch`) that `holdRepeat`
-- | repeats every frame. Which board a key drives comes from the seats' key assignment
-- | (`Jelly.Players`).
module Jelly.Input (wireKeys, wireTouch, poll) where

import Prelude

import Data.Array (catMaybes, elem, length, mapWithIndex, updateAt, (!!))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App, firstHuman, padIdle, stopSoftDrop)
import Jelly.Dom (Pad)
import Jelly.Dom as D
import Jelly.Game (doInput, start, togglePause)
import Jelly.Ids as Id
import Jelly.Logic (Action(..))
import Jelly.Players (Keys(..), keyAction)

-- | Read controllers and repeat held touch buttons; call once per frame.
poll :: App -> Number -> Effect Unit
poll app dt = do
  g <- Ref.read app.g
  when (g.running && not g.paused) do
    pollPads app dt
    holdRepeat app dt

-- | How many controllers are read.
padsMax :: Int
padsMax = 2

-- | Holding left or right repeats after `repeatDelayMs`, then every `repeatMs`.
repeatDelayMs :: Number
repeatDelayMs = 200.0

repeatMs :: Number
repeatMs = 70.0

-- | The keys that pause, and the one that starts a game from the setup screen.
pauseKeys :: Array String
pauseKeys = [ "KeyP", "Escape" ]

startKey :: String
startKey = "Enter"

-- | The controller button that triggers each action (`Dom.Pad` fields: l/r/d the pad
-- | directions, h hard drop, rr/rl the two turn buttons).
padButtons :: Array (Tuple (Pad -> Boolean) Action)
padButtons =
  [ Tuple _.l ALeft, Tuple _.r ARight, Tuple _.d ADown, Tuple _.h AHard, Tuple _.rr ARotR, Tuple _.rl ARotL ]

-- | For each seat that uses a controller: a button just pressed gives its action once;
-- | left/right then repeat (`repeat`). Releasing down ends the soft drop.
pollPads :: App -> Number -> Effect Unit
pollPads app dt = do
  g <- Ref.read app.g
  for_ (mapWithIndex Tuple g.keys) \(Tuple i k) -> case k of
    PadKeys n | n < padsMax -> do
      p <- D.gamepad n
      when p.ok do
        ps <- Ref.read app.pads
        let
          prev = fromMaybe padIdle (ps !! i)
          -- left/right repeat after a delay, then steadily
          repeat held was r act
            | not held = pure 0.0
            | not was = pure repeatDelayMs
            | r - dt <= 0.0 = doInput app i act true $> repeatMs
            | otherwise = pure (r - dt)
        for_ padButtons \(Tuple btn act) ->
          when (btn p && not (btn prev.buttons)) (doInput app i act false)
        when (not p.d && prev.buttons.d) (stopSoftDrop app i)
        repL <- repeat p.l prev.buttons.l prev.repL ALeft
        repR <- repeat p.r prev.buttons.r prev.repR ARight
        Ref.modify_ (\xs -> fromMaybe xs (updateAt i { buttons: p, repL, repR } xs)) app.pads
    _ -> pure unit

-- | Repeat left/right while a touch button is held.
holdRepeat :: App -> Number -> Effect Unit
holdRepeat app dt = do
  g <- Ref.read app.g
  case g.hold of
    Just h | h.act == ALeft || h.act == ARight -> do
      let t = h.t + dt
      if t >= repeatMs then do
        Ref.write g { hold = Just h { t = 0.0 } } app.g
        firstHuman app >>= \mi -> for_ mi \i -> doInput app i h.act true
      else Ref.write g { hold = Just h { t = t } } app.g
    _ -> pure unit

-- | Keyboard: P/Escape pauses, Enter starts a game from the setup screen, and every other
-- | key goes to the boards whose seat uses it. Returning true tells the browser the key was
-- | used (so that arrow keys do not scroll the page).
wireKeys :: App -> Effect Unit
wireKeys app = do
  D.onKeyDown \code rep -> do
    g <- Ref.read app.g
    if elem code pauseKeys then togglePause app $> true
    else if not g.running then do
      -- the start key starts a game from the setup screen
      oh <- D.byId Id.overlay >>= D.isHidden
      sh <- D.byId Id.setupBox >>= D.isHidden
      if code == startKey && not oh && not sh then start app $> true else pure false
    else do
      let hits = catMaybes (mapWithIndex (\i k -> Tuple i <$> keyAction k code) g.keys)
      for_ hits \(Tuple i a) -> doInput app i a rep
      pure (length hits > 0)
  D.onKeyUp \code -> do
    g <- Ref.read app.g
    for_ (mapWithIndex Tuple g.keys) \(Tuple i k) ->
      when (keyAction k code == Just ADown) (stopSoftDrop app i)

-- | The on-screen buttons drive the first person's board. A press acts once at once and
-- | then, for left/right, repeats after a longer pause (as long as a controller's, as `t`
-- | starts below 0).
wireTouch :: App -> Effect Unit
wireTouch app = for_ buttons \(Tuple id act) -> D.byId id >>= \el -> D.onHold el
  ( do
      firstHuman app >>= \mi -> for_ mi \i -> doInput app i act false
      Ref.modify_ (_ { hold = Just { act, t: repeatMs - repeatDelayMs } }) app.g
  )
  ( do
      Ref.modify_ (_ { hold = Nothing }) app.g
      when (act == ADown) $ firstHuman app >>= \mi -> for_ mi (stopSoftDrop app)
  )
  where
  buttons = [ Tuple Id.touchLeft ALeft, Tuple Id.touchRight ARight, Tuple Id.touchDown ADown, Tuple Id.touchTurnLeft ARotL, Tuple Id.touchTurnRight ARotR ]
