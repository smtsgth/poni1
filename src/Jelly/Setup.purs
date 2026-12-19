-- | The setup screen: number of players, who sits at each board, and the
-- | neural CPU's training card (its buttons and the choices of how many
-- | practice games and how many take part).
module Jelly.Setup (wireSetup, renderSetup) where

import Prelude

import Data.Array (length, updateAt, zip, (..), head)
import Data.Foldable (for_)
import Data.Int (floor, fromString, round, toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (log, log10e, pow)
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App, draw, seatsInPlay)
import Jelly.Brain (renderBrain, freshId, keep, progress, useBrain, useNew)
import Jelly.Brains (deleteSlot, newBrain, slots)
import Jelly.Dom as D
import Jelly.Game (build, start)
import Jelly.Players (Seat, controlsHelp, parseSeat, seatChoices, seatCode)
import Jelly.Practice (endPractice, practice)
import Jelly.Settings as S
import Jelly.Sound as A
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

-- | Say how long jellies take to vanish, in seconds.
showPop :: Number -> Effect Unit
showPop ms = D.byId "popv" >>= \el -> D.setText el (show (Number.round (ms / 10.0) / 100.0) <> "秒")

-- | Say how long one row takes to fall, in seconds.
showDrop :: Number -> Effect Unit
showDrop ms = D.byId "dropv" >>= \el -> D.setText el (show (Number.round (ms * 10.0) / 10000.0) <> "秒")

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
  pop <- D.byId "popms"
  g0 <- Ref.read app.g
  D.setValue pop (show g0.pop)
  showPop g0.pop
  D.onInput pop \v -> for_ (Number.fromString v) \x -> do
    Ref.modify_ (_ { pop = x }) app.g
    S.savePop x
    showPop x
  dropEl <- D.byId "dropms"
  D.setValue dropEl (show g0.drop)
  showDrop g0.drop
  D.onInput dropEl \v -> for_ (Number.fromString v) \x -> do
    Ref.modify_ (_ { drop = x }) app.g
    S.saveDrop x
    showDrop x
  D.onClickId "go" (start app)
  D.onClickId "again" (start app)
  D.onClickId "back" (showSetup app)
  D.onClickId "menu" (showSetup app)

-- ---- the neural CPU's training card ----

-- | The slider runs 0..600 in hundredths of a power of ten, so the number of
-- | practice games goes from 1 up to a million, kept to two significant figures.
countAt :: Int -> Int
countAt pos =
  let
    x = pow 10.0 (toNumber pos / 100.0)
    mag = pow 10.0 (toNumber (max 0 (floor (log x * log10e + 1.0e-9) - 1)))
  in
    max 1 (round (toNumber (round (x / mag)) * mag))

defaultPos :: Int
defaultPos = 170

wireTrainer :: App -> Effect Unit
wireTrainer app = do
  D.onClickId "nnlearn" (keep app (\m -> m { learn = not m.learn }))
  rng <- D.byId "nnrange"
  num <- D.byId "nnnum"
  let
    posOf v = fromMaybe defaultPos (fromString v)
    showCount v = D.setText num (show (countAt (posOf v)) <> " 試合")
  D.setValue rng (show defaultPos)
  showCount (show defaultPos)
  D.onInput rng showCount
  pl <- D.byId "nnplayers"
  D.setOptions pl (map (\n -> { value: show n, label: show n <> " 人対戦" }) [ 2, 3, 4 ])
  D.onClickId "nntrain" do
    n <- D.getValue rng
    ps <- D.getValue pl
    progress ""
    practice app (countAt (posOf n)) (fromMaybe 2 (fromString ps))
  for_ [ "nnstop", "nnstop2" ] \id -> D.onClickId id (endPractice app "練習をとめました")
  D.onClickId "nnreset" do
    keep app (\m -> (newBrain m.id m.name) { learn = m.learn })
    progress "学習をリセットしました"
  -- saved brains
  D.byId "nnslot" >>= \slotSel -> D.onChange slotSel \v -> for_ (fromString v) (useBrain app)
  D.byId "nnname" >>= \el -> D.onChange el \v -> keep app (_ { name = if v == "" then "ニューラル" else v })
  D.onClickId "nnnew" do
    id <- freshId
    m <- Ref.read app.brain
    useNew app ((newBrain id ("ニューラル" <> show id)) { learn = m.learn })
  D.onClickId "nncopy" do
    m <- Ref.read app.brain
    id <- freshId
    useNew app m { id = id, name = m.name <> "のコピー" }
  D.onClickId "nndel" do
    m <- Ref.read app.brain
    deleteSlot m.id
    rest <- slots
    for_ (head rest) \s -> useBrain app s.id
    progress "削除しました"
