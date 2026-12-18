-- | The setup screen: number of players and who sits at each board.
module Jelly.Setup (wireSetup, renderSetup) where

import Prelude

import Data.Array (length, updateAt, zip, (..))
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App, draw, seatsInPlay)
import Jelly.Dom as D
import Jelly.Game (build, start)
import Jelly.Players (Seat, controlsHelp, parseSeat, seatChoices, seatCode)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.Brain (renderBrain)
import Jelly.Trainer (wireTrainer)
import Jelly.View (Panel(..), showPanel)

setPlayers :: App -> Int -> Effect Unit
setPlayers app n = do
  Ref.modify_ (_ { players = n }) app.g
  S.savePlayers n
  renderSetup app
  build app

setSeat :: App -> Int -> Seat -> Effect Unit
setSeat app i seat = do
  g <- Ref.modify (\x -> x { seats = fromMaybe x.seats (updateAt i seat x.seats) }) app.g
  S.saveSeats g.seats
  renderSetup app
  build app

-- | Show the player-count buttons, a seat menu per player and the controls line.
renderSetup :: App -> Effect Unit
renderSetup app = do
  g <- Ref.read app.g
  let seats = seatsInPlay g
  for_ (1 .. 4) \k -> D.byId ("np" <> show k) >>= \b -> D.setAttr b "aria-pressed" (show (k == g.players))
  host <- D.byId "slots"
  D.clear host
  for_ (zip (0 .. (length seats - 1)) seats) \(Tuple i seat) -> do
    lab <- D.create "label" [ Tuple "class" "slot" ] ""
    D.create "span" [] ("P" <> show (i + 1)) >>= D.appendTo lab
    sel <- D.create "select" [ Tuple "data-i" (show i) ] ""
    D.setOptions sel (map (\c -> { value: seatCode c.seat, label: c.label }) seatChoices)
    D.setValue sel (seatCode seat)
    D.onChange sel \v -> for_ (parseSeat v) (setSeat app i)
    D.appendTo lab sel
    D.appendTo host lab
  D.byId "ctl" >>= (_ `D.setText` controlsHelp seats)
  renderBrain app

-- | Leave a game for the setup screen.
showSetup :: App -> Effect Unit
showSetup app = do
  Ref.modify_ (_ { running = false, paused = false }) app.g
  A.resume
  D.byId "pov" >>= (_ `D.setHidden` true)
  showPanel SetupPanel
  renderSetup app

-- | Show the state of the two switches in the side panel.
renderQuick :: App -> Effect Unit
renderQuick app = do
  g <- Ref.read app.g
  D.byId "qon" >>= \b -> D.setAttr b "aria-pressed" (show (not g.quick))
  D.byId "qoff" >>= \b -> D.setAttr b "aria-pressed" (show g.quick)
  D.byId "gon" >>= \b -> D.setAttr b "aria-pressed" (show g.grid)
  D.byId "goff" >>= \b -> D.setAttr b "aria-pressed" (show (not g.grid))

wireSetup :: App -> Effect Unit
wireSetup app = do
  for_ (1 .. 4) \n -> D.byId ("np" <> show n) >>= \b -> D.onClick b (setPlayers app n)
  wireTrainer app
  for_ [ Tuple "qon" false, Tuple "qoff" true ] \(Tuple id q) -> D.onClickId id do
    Ref.modify_ (_ { quick = q }) app.g
    S.saveQuick q
    renderQuick app
  for_ [ Tuple "gon" true, Tuple "goff" false ] \(Tuple id on) -> D.onClickId id do
    Ref.modify_ (_ { grid = on }) app.g
    S.saveGrid on
    renderQuick app
    -- a paused game is not drawn each frame, so show the change now
    D.nowMs >>= draw app
  renderQuick app
  D.onClickId "go" (start app)
  D.onClickId "again" (start app)
  D.onClickId "back" (showSetup app)
  D.onClickId "menu" (showSetup app)
