-- | Every control here is a button or slider that already exists in `index.html`; this module
-- | finds each by its id and connects it. A choice is applied to the game's state (`app.g`),
-- | saved (`Jelly.Settings`) and shown again (the pressed look of a button is the attribute
-- | `aria-pressed`). Ids: np1-4 player count; qon/qoff CPU speed; gon/goff grid dots;
-- | th0-3 neural thinking; minchain 連鎖縛り; popms/dropms/cpuwait/alarm sliders; nn* the
-- | neural CPU's card.
-- |
-- | The setup screen: number of players, who sits at each board, and the
-- | neural CPU's training card (its buttons and the choices of how many
-- | practice games and how many take part).
module Jelly.Setup (wireSetup, renderSetup) where

import Prelude

import Data.Array (filter, head, length, updateAt, zip, (..))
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
import FFI.Files as F
import Jelly.Brains (brainsList, builtinId, deleteSlot, fromFile, learnSetting, newBrain, saveLearn, slots)
import Jelly.Dom as D
import Jelly.Game (build, start)
import Jelly.Players (Seat, controlsHelp, parseSeat, seatChoices, seatCode)
import Jelly.Practice (endPractice, imitate, practice)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.View (Panel(..), showPanel)

-- | Change the number of players: save, redraw the setup screen and rebuild the boards.
setPlayers :: App -> Int -> Effect Unit
setPlayers app n = do
  Ref.modify_ (_ { players = n }) app.g
  S.savePlayers n
  renderSetup app
  build app

-- | Change who sits at board `i`.
setSeat :: App -> Int -> Seat -> Effect Unit
setSeat app i seat = do
  g <- Ref.modify (\x -> x { seats = fromMaybe x.seats (updateAt i seat x.seats) }) app.g
  S.saveSeats g.seats
  renderSetup app
  build app

-- | Show the player-count buttons, a seat menu per player, the controls line and 連鎖縛り.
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
  renderRule g.players g.minChain
  renderBrain app

-- | Say what the chosen 連鎖縛り does (nothing when there is none).
renderRule :: Int -> Int -> Effect Unit
renderRule players n = do
  D.byId "minchain" >>= (_ `D.setValue` show n)
  D.byId "minchainnote" >>= (_ `D.setText` note)
  where
  note
    | n <= 1 = ""
    | players == 1 = "対戦で使うルールです"
    | otherwise = show n <> "連鎖未満では、おじゃまを送れません（相殺は可）"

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
  for_ [ 0, 1, 2, 3 ] \k -> D.byId ("th" <> show k) >>= \b -> D.setAttr b "aria-pressed" (show (g.think == k))
  D.byId "qon" >>= \b -> D.setAttr b "aria-pressed" (show (not g.quick))
  D.byId "qoff" >>= \b -> D.setAttr b "aria-pressed" (show g.quick)
  D.byId "gon" >>= \b -> D.setAttr b "aria-pressed" (show g.grid)
  D.byId "goff" >>= \b -> D.setAttr b "aria-pressed" (show (not g.grid))

-- | A time slider in ms: show the saved value, and on change hand the value to `keep`,
-- | with the label in seconds.
wireTime :: String -> String -> Number -> (Number -> Effect Unit) -> Effect Unit
wireTime sliderId labelId start keep = do
  slider <- D.byId sliderId
  label <- D.byId labelId
  let
    show' ms = D.setText label (show (Number.round (ms / 10.0) / 100.0) <> "秒")
  D.setValue slider (show start)
  show' start
  D.onInput slider \v -> for_ (Number.fromString v) \x -> keep x *> show' x

-- | Connect the whole setup screen: player count, CPU speed, thinking, dots, the time sliders,
-- | the start/back/menu buttons, and the neural CPU's card (`wireTrainer`).
wireSetup :: App -> Effect Unit
wireSetup app = do
  for_ (1 .. 4) \n -> D.byId ("np" <> show n) >>= \b -> D.onClick b (setPlayers app n)
  wireTrainer app
  rule <- D.byId "minchain"
  D.setOptions rule (map (\n -> { value: show n, label: if n == 1 then "なし" else show n <> "連鎖以上" }) (1 .. S.maxMinChain))
  D.onChange rule \v -> for_ (fromString v) \n -> do
    g <- Ref.modify (_ { minChain = n }) app.g
    S.saveMinChain n
    renderRule g.players n
  for_ [ Tuple "qon" false, Tuple "qoff" true ] \(Tuple id q) -> D.onClickId id do
    Ref.modify_ (_ { quick = q }) app.g
    S.saveQuick q
    renderQuick app
  for_ [ 0, 1, 2, 3 ] \k -> D.onClickId ("th" <> show k) do
    Ref.modify_ (_ { think = k }) app.g
    S.saveThink k
    renderQuick app
  for_ [ Tuple "gon" true, Tuple "goff" false ] \(Tuple id on) -> D.onClickId id do
    Ref.modify_ (_ { grid = on }) app.g
    S.saveGrid on
    renderQuick app
    -- a paused game is not drawn each frame, so show the change now
    D.nowMs >>= draw app
  renderQuick app
  g0 <- Ref.read app.g
  wireTime "popms" "popv" g0.pop \x -> Ref.modify_ (_ { pop = x }) app.g *> S.savePop x
  wireTime "dropms" "dropv" g0.drop \x -> Ref.modify_ (_ { drop = x }) app.g *> S.saveDrop x
  waitSlider <- D.byId "cpuwait"
  waitLabel <- D.byId "waitv"
  let showWait x = D.setText waitLabel (show (round x) <> "ms")
  D.setValue waitSlider (show g0.wait)
  showWait g0.wait
  D.onInput waitSlider \v -> for_ (Number.fromString v) \x -> Ref.modify_ (_ { wait = x }) app.g *> S.saveWait x *> showWait x
  alarmSlider <- D.byId "alarm"
  alarmLabel <- D.byId "alarmv"
  let showAlarm n = D.setText alarmLabel (show n <> "個以上")
  D.setValue alarmSlider (show g0.alarm)
  showAlarm g0.alarm
  D.onInput alarmSlider \v -> for_ (fromString v) \n -> Ref.modify_ (_ { alarm = n }) app.g *> S.saveAlarm n *> showAlarm n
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

-- | The slider's first position: 10^1.7, about 50 games.
defaultPos :: Int
defaultPos = 170

-- | The neural CPU's card: learning on/off, the count slider, how many CPUs play each
-- | self-play game (2-4), the start buttons (self-play, imitation; imitation is capped at 400
-- | games because a game takes long), stop, reset, and the list of weights.
wireTrainer :: App -> Effect Unit
wireTrainer app = do
  D.onClickId "nnlearn" do
    m <- Ref.read app.brain
    when (m.id /= builtinId) do
      saveLearn (not m.learn)
      keep app (_ { learn = not m.learn })
  rng <- D.byId "nnrange"
  num <- D.byId "nnnum"
  let
    posOf v = fromMaybe defaultPos (fromString v)
    showCount v = D.setText num (show (countAt (posOf v)) <> " 試合")
  D.setValue rng (show defaultPos)
  showCount (show defaultPos)
  D.onInput rng showCount
  -- how many CPUs play each practice game
  size <- Ref.new 2
  for_ [ 2, 3, 4 ] \k -> D.onClickId ("nnp" <> show k) do
    Ref.write k size
    for_ [ 2, 3, 4 ] \j -> D.byId ("nnp" <> show j) >>= \b -> D.setAttr b "aria-pressed" (show (j == k))
  D.onClickId "nntrain" do
    -- the built-in weights stay as they are: practice goes to a copy of them
    cur <- Ref.read app.brain
    when (cur.id == builtinId) (copyBrain app)
    n <- D.getValue rng
    ps <- Ref.read size
    progress ""
    practice app (countAt (posOf n)) ps
  D.onClickId "nnimit" do
    n <- D.getValue rng
    progress ""
    imitate app (min 400 (countAt (posOf n)))
  for_ [ "nnstop", "nnstop2" ] \id -> D.onClickId id (endPractice app "自己対戦学習をとめました")
  D.onClickId "nnreset" do
    cur <- Ref.read app.brain
    when (cur.id /= builtinId) do
      keep app (\m -> (newBrain m.id m.name) { learn = m.learn })
      progress "学習をリセットしました"
  wireSlots app
  wireFiles app

-- | The list of saved weights: switch, rename, add, copy, delete.
wireSlots :: App -> Effect Unit
wireSlots app = do
  D.byId "nnslot" >>= \slotSel -> D.onChange slotSel \v -> for_ (fromString v) (useBrain app)
  D.byId "nnname" >>= \el -> D.onChange el \v -> keep app (_ { name = if v == "" then "ニューラル" else v })
  D.onClickId "nnnew" do
    id <- freshId
    learn <- learnSetting
    useNew app ((newBrain id ("ニューラル" <> show id)) { learn = learn })
  D.onClickId "nncopy" (copyBrain app)
  D.onClickId "nndel" do
    m <- Ref.read app.brain
    when (m.id /= builtinId) do
      deleteSlot m.id
      rest <- slots
      -- the first stored brain, or the built-in one when none is left
      for_ (head (filter (\s -> s.id /= builtinId) rest <> rest)) \s -> useBrain app s.id
      progress "削除しました"

-- | Save a copy of the brain in use, under a new number, and switch to it.
copyBrain :: App -> Effect Unit
copyBrain app = do
  m <- Ref.read app.brain
  id <- freshId
  learn <- learnSetting
  useNew app m { id = id, name = m.name <> "のコピー", learn = learn }

-- | Weight files: JSON or safetensors, one brain or all the saved ones; reading tells them apart.
wireFiles :: App -> Effect Unit
wireFiles app = do
  safe <- Ref.new false
  for_ [ Tuple "nnjson" false, Tuple "nnsafe" true ] \(Tuple id v) -> D.onClickId id do
    Ref.write v safe
    D.byId "nnjson" >>= \b -> D.setAttr b "aria-pressed" (show (not v))
    D.byId "nnsafe" >>= \b -> D.setAttr b "aria-pressed" (show v)
  D.onClickId "nnsave" do
    m <- Ref.read app.brain
    s <- Ref.read safe
    if s then F.downloadBytes (m.name <> ".safetensors") (F.brainBytes m)
    else F.download (m.name <> ".json") (F.brainFileJson m)
    progress ("「" <> m.name <> "」をファイルに保存しました")
  D.onClickId "nnsaveall" do
    all' <- brainsList
    s <- Ref.read safe
    if s then F.downloadBytes "purujelly-brains.safetensors" (F.brainsBytes all')
    else F.download "purujelly-brains.json" (F.brainsJson all')
    progress "保存されている重みをすべてファイルに保存しました"
  D.onClickId "nnload" $ F.pickBrains \raws -> case fromFile raws of
    [] -> progress "読み込めるニューラルネットワークがファイルにありません"
    found -> do
      for_ found \b -> do
        id <- freshId
        learn <- learnSetting
        useNew app { id, name: if b.name == "" then "ニューラル" <> show id else b.name, net: b.net, games: b.games, learn }
      progress (show (length found) <> " 個の重みをファイルから読み込みました")
