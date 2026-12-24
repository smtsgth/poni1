-- | Every control here is a button or slider that already exists in `index.html`; this module
-- | finds each by its id (`Jelly.Ids`) and connects it. A choice is applied to the game's
-- | state (`app.g`), saved (`Jelly.Settings`) and shown again (the pressed look of a button is
-- | the attribute `aria-pressed`).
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
import Jelly.Config (alarmMax, alarmMin, fallMsMax, maxMinChain, maxPlayers, noMinChain, popMsMax, thinkBest, thinkLight, waitMaxMs)
import Jelly.Brain (renderBrain, freshId, keep, progress, useBrain, useNew)
import FFI.Files as F
import Jelly.Brains (brainLabel, brainsList, builtinId, defaultName, deleteSlot, fromFile, learnSetting, newBrain, saveLearn, slots)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Game (build, start)
import Jelly.Players (Seat, controlsHelp, parseSeat, playerName, seatChoices, seatCode)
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
  for_ (1 .. maxPlayers) \k -> D.byId (Id.playersButton k) >>= \b -> D.setAttr b "aria-pressed" (show (k == g.players))
  host <- D.byId Id.seats
  D.clear host
  for_ (zip (0 .. (length seats - 1)) seats) \(Tuple i seat) -> do
    lab <- D.create "label" [ Tuple "class" "slot" ] ""
    D.create "span" [] (playerName i) >>= D.appendTo lab
    sel <- D.create "select" [ Tuple "data-i" (show i) ] ""
    D.setOptions sel (map (\c -> { value: seatCode c.seat, label: c.label }) seatChoices)
    D.setValue sel (seatCode seat)
    D.onChange sel \v -> for_ (parseSeat v) (setSeat app i)
    D.appendTo lab sel
    D.appendTo host lab
  D.byId Id.controlsLine >>= (_ `D.setText` controlsHelp seats)
  renderRule g.players g.minChain
  renderBrain app

-- | Say what the chosen 連鎖縛り does (nothing when there is none).
renderRule :: Int -> Int -> Effect Unit
renderRule players n = do
  D.byId Id.minChain >>= (_ `D.setValue` show n)
  D.byId Id.minChainNote >>= (_ `D.setText` note)
  where
  note
    | n <= noMinChain = ""
    | players == 1 = "対戦で使うルールです"
    | otherwise = show n <> "連鎖未満では、おじゃまを送れません（相殺は可）"

-- | Leave a game for the setup screen.
showSetup :: App -> Effect Unit
showSetup app = do
  Ref.modify_ (_ { running = false, paused = false }) app.g
  A.resume
  D.byId Id.pauseOverlay >>= (_ `D.setHidden` true)
  showPanel SetupPanel
  renderSetup app

-- | Show the state of the two switches in the side panel.
renderQuick :: App -> Effect Unit
renderQuick app = do
  g <- Ref.read app.g
  for_ (thinkLight .. thinkBest) \k -> D.byId (Id.thinkButton k) >>= \b -> D.setAttr b "aria-pressed" (show (g.think == k))
  D.byId Id.quickOn >>= \b -> D.setAttr b "aria-pressed" (show (not g.quick))
  D.byId Id.quickOff >>= \b -> D.setAttr b "aria-pressed" (show g.quick)
  D.byId Id.gridOn >>= \b -> D.setAttr b "aria-pressed" (show g.grid)
  D.byId Id.gridOff >>= \b -> D.setAttr b "aria-pressed" (show (not g.grid))

-- | A slider of `index.html`, with its limits taken from `Jelly.Config` (the value is set
-- | after them, or the browser would clamp it).
slider :: String -> String -> String -> Effect D.Element
slider id lo hi = do
  el <- D.byId id
  D.setAttr el "min" lo
  D.setAttr el "max" hi
  pure el

-- | A time slider in ms: show the saved value, and on change hand the value to `keep`,
-- | with the label in seconds.
wireTime :: String -> String -> Number -> Number -> (Number -> Effect Unit) -> Effect Unit
wireTime sliderId labelId max' start keep = do
  el <- slider sliderId "0" (show (round max'))
  label <- D.byId labelId
  let
    show' ms = D.setText label (show (Number.round (ms / 10.0) / 100.0) <> "秒")
  D.setValue el (show start)
  show' start
  D.onInput el \v -> for_ (Number.fromString v) \x -> keep x *> show' x

-- | Connect the whole setup screen: player count, CPU speed, thinking, dots, the time sliders,
-- | the start/back/menu buttons, and the neural CPU's card (`wireTrainer`).
wireSetup :: App -> Effect Unit
wireSetup app = do
  for_ (1 .. maxPlayers) \n -> D.byId (Id.playersButton n) >>= \b -> D.onClick b (setPlayers app n)
  wireTrainer app
  rule <- D.byId Id.minChain
  D.setOptions rule (map (\n -> { value: show n, label: if n == noMinChain then "なし" else show n <> "連鎖以上" }) (noMinChain .. maxMinChain))
  D.onChange rule \v -> for_ (fromString v) \n -> do
    g <- Ref.modify (_ { minChain = n }) app.g
    S.saveMinChain n
    renderRule g.players n
  for_ [ Tuple Id.quickOn false, Tuple Id.quickOff true ] \(Tuple id q) -> D.onClickId id do
    Ref.modify_ (_ { quick = q }) app.g
    S.saveQuick q
    renderQuick app
  for_ (thinkLight .. thinkBest) \k -> D.onClickId (Id.thinkButton k) do
    Ref.modify_ (_ { think = k }) app.g
    S.saveThink k
    renderQuick app
  for_ [ Tuple Id.gridOn true, Tuple Id.gridOff false ] \(Tuple id on) -> D.onClickId id do
    Ref.modify_ (_ { grid = on }) app.g
    S.saveGrid on
    renderQuick app
    -- a paused game is not drawn each frame, so show the change now
    D.nowMs >>= draw app
  renderQuick app
  g0 <- Ref.read app.g
  wireTime Id.popSlider Id.popLabel popMsMax g0.pop \x -> Ref.modify_ (_ { pop = x }) app.g *> S.savePop x
  wireTime Id.fallSlider Id.fallLabel fallMsMax g0.drop \x -> Ref.modify_ (_ { drop = x }) app.g *> S.saveDrop x
  waitSlider <- slider Id.waitSlider "0" (show (round waitMaxMs))
  waitLabel <- D.byId Id.waitLabel
  let showWait x = D.setText waitLabel (show (round x) <> "ms")
  D.setValue waitSlider (show g0.wait)
  showWait g0.wait
  D.onInput waitSlider \v -> for_ (Number.fromString v) \x -> Ref.modify_ (_ { wait = x }) app.g *> S.saveWait x *> showWait x
  alarmSlider <- slider Id.alarmSlider (show alarmMin) (show alarmMax)
  alarmLabel <- D.byId Id.alarmLabel
  let showAlarm n = D.setText alarmLabel (show n <> "個以上")
  D.setValue alarmSlider (show g0.alarm)
  showAlarm g0.alarm
  D.onInput alarmSlider \v -> for_ (fromString v) \n -> Ref.modify_ (_ { alarm = n }) app.g *> S.saveAlarm n *> showAlarm n
  D.onClickId Id.start (start app)
  D.onClickId Id.again (start app)
  D.onClickId Id.back (showSetup app)
  D.onClickId Id.menu (showSetup app)

-- ---- the neural CPU's training card ----

-- | The count slider has this many steps to each power of ten, and runs to `countSliderMax`
-- | (a million practice games).
stepsPerDecade :: Number
stepsPerDecade = 100.0

countSliderMax :: Int
countSliderMax = 600

-- | The number of practice games at slider position `pos`: from 1 up, kept to two
-- | significant figures.
countAt :: Int -> Int
countAt pos =
  let
    x = pow 10.0 (toNumber pos / stepsPerDecade)
    mag = pow 10.0 (toNumber (max 0 (floor (log x * log10e + 1.0e-9) - 1)))
  in
    max 1 (round (toNumber (round (x / mag)) * mag))

-- | The slider's first position: 10^1.7, about 50 games.
defaultPos :: Int
defaultPos = 170

-- | How many CPUs play each practice game: the fewest (and first choice).
practiceSizeMin :: Int
practiceSizeMin = 2

-- | Imitation is capped at this many games, because a game takes long.
imitateGamesMax :: Int
imitateGamesMax = 400

-- | The name of the files that keep all the weights.
backupName :: String
backupName = "purujelly-brains"

-- | The neural CPU's card: learning on/off, the count slider, how many CPUs play each
-- | self-play game, the start buttons (self-play, imitation), stop, reset, and the list
-- | of weights.
wireTrainer :: App -> Effect Unit
wireTrainer app = do
  D.onClickId Id.nnLearn do
    m <- Ref.read app.brain
    when (m.id /= builtinId) do
      saveLearn (not m.learn)
      keep app (_ { learn = not m.learn })
  rng <- slider Id.nnCountSlider "0" (show countSliderMax)
  num <- D.byId Id.nnCountLabel
  let
    posOf v = fromMaybe defaultPos (fromString v)
    showCount v = D.setText num (show (countAt (posOf v)) <> " 試合")
  D.setValue rng (show defaultPos)
  showCount (show defaultPos)
  D.onInput rng showCount
  -- how many CPUs play each practice game
  let sizes = practiceSizeMin .. maxPlayers
  size <- Ref.new practiceSizeMin
  for_ sizes \k -> D.onClickId (Id.nnPracticeSize k) do
    Ref.write k size
    for_ sizes \j -> D.byId (Id.nnPracticeSize j) >>= \b -> D.setAttr b "aria-pressed" (show (j == k))
  D.onClickId Id.nnTrain do
    -- the built-in weights stay as they are: practice goes to a copy of them
    cur <- Ref.read app.brain
    when (cur.id == builtinId) (copyBrain app)
    n <- D.getValue rng
    ps <- Ref.read size
    progress ""
    practice app (countAt (posOf n)) ps
  D.onClickId Id.nnImitate do
    n <- D.getValue rng
    progress ""
    imitate app (min imitateGamesMax (countAt (posOf n)))
  for_ [ Id.nnStop, Id.nnLiveStop ] \id -> D.onClickId id (endPractice app "自己対戦学習をとめました")
  D.onClickId Id.nnReset do
    cur <- Ref.read app.brain
    when (cur.id /= builtinId) do
      keep app (\m -> (newBrain m.id m.name) { learn = m.learn })
      progress "学習をリセットしました"
  wireSlots app
  wireFiles app

-- | The list of saved weights: switch, rename, add, copy, delete.
wireSlots :: App -> Effect Unit
wireSlots app = do
  D.byId Id.nnSlot >>= \slotSel -> D.onChange slotSel \v -> for_ (fromString v) (useBrain app)
  D.byId Id.nnName >>= \el -> D.onChange el \v -> keep app (_ { name = if v == "" then brainLabel else v })
  D.onClickId Id.nnNew do
    id <- freshId
    learn <- learnSetting
    useNew app ((newBrain id (defaultName id)) { learn = learn })
  D.onClickId Id.nnCopy (copyBrain app)
  D.onClickId Id.nnDelete do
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
  for_ [ Tuple Id.nnJson false, Tuple Id.nnSafetensors true ] \(Tuple id v) -> D.onClickId id do
    Ref.write v safe
    D.byId Id.nnJson >>= \b -> D.setAttr b "aria-pressed" (show (not v))
    D.byId Id.nnSafetensors >>= \b -> D.setAttr b "aria-pressed" (show v)
  D.onClickId Id.nnSave do
    m <- Ref.read app.brain
    s <- Ref.read safe
    if s then F.downloadBytes (m.name <> ".safetensors") (F.brainBytes m)
    else F.download (m.name <> ".json") (F.brainFileJson m)
    progress ("「" <> m.name <> "」をファイルに保存しました")
  D.onClickId Id.nnSaveAll do
    all' <- brainsList
    s <- Ref.read safe
    if s then F.downloadBytes (backupName <> ".safetensors") (F.brainsBytes all')
    else F.download (backupName <> ".json") (F.brainsJson all')
    progress "保存されている重みをすべてファイルに保存しました"
  D.onClickId Id.nnLoad $ F.pickBrains \raws -> case fromFile raws of
    [] -> progress "読み込めるニューラルネットワークがファイルにありません"
    found -> do
      for_ found \b -> do
        id <- freshId
        learn <- learnSetting
        useNew app { id, name: if b.name == "" then defaultName id else b.name, net: b.net, games: b.games, learn }
      progress (show (length found) <> " 個の重みをファイルから読み込みました")
