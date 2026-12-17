-- | Game flow: building boards, starting, moves and their effects, and the end.
module Jelly.Game
  ( build
  , start
  , doInput
  , advance
  , togglePause
  , updSide
  ) where

import Prelude

import Data.Array (filter, find, length, replicate, updateAt, zip, (!!), (..))

import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Number as Number
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import Jelly.App (App, ensurePairs, envOf, firstHuman, modifyBoard, padIdle, relayout, seatsInPlay, withView)
import Jelly.Background as BG
import Jelly.AI (neuralLevel)
import Jelly.AI.Neural (learn, learnRate)
import Jelly.Core (Board, Experience, Phase(..))
import Jelly.Dom as D
import Jelly.Logic (Action(..), Ev(..), Step, input, newBoard, resetBoard, update)
import Jelly.Music as Music
import Jelly.Players (assignKeys, boardLabel, cpuLevel, cpuName)
import Jelly.Settings as S
import Jelly.Sound (Wave(..))
import Jelly.Sound as A
import Jelly.View (Panel(..), banner, clearBoards, makeBoard, showPanel)

-- ---- events ----

sfx :: Ev -> Effect Unit
sfx = case _ of
  EvMove -> A.tone 330.0 0.04 Triangle 0.04 0.0
  EvRotate -> A.tone 520.0 0.06 Sine 0.05 1.4
  EvLock -> A.tone 180.0 0.1 Sine 0.08 0.6
  EvChain c -> for_ (zip [ 0, 4, 7, 12 ] [ 0, 55, 110, 165 ]) \(Tuple st ms) ->
    D.after ms (A.tone (440.0 * Number.pow 2.0 (toNumber (st + c * 2) / 12.0)) 0.12 Sine 0.07 0.0)
  EvGarbage -> A.tone 120.0 0.25 Square 0.05 0.5
  EvLose -> A.tone 300.0 0.5 Triangle 0.08 0.3
  EvAttack _ -> pure unit
  EvLearn _ -> pure unit

-- | Store a board's new state and act on its events.
applyStep :: App -> Int -> Step -> Effect Unit
applyStep app i st = do
  Ref.modify_ (\bs -> fromMaybe bs (updateAt i st.b bs)) app.boards
  g <- Ref.read app.g
  for_ st.evs \ev -> do
    -- in a match only people's boards make sounds
    when (isNothing st.b.cpu || g.players == 1) (sfx ev)
    case ev of
      EvAttack n -> attack app i n
      EvLearn e -> learnFrom app e
      EvLose -> do
        when (g.players > 1) $ withView app i (_ `banner` "まけ…")
        checkEnd app
      _ -> pure unit

-- | The neural CPU learns from its play while the setting is on.
learnFrom :: App -> Experience -> Effect Unit
learnFrom app e = Ref.modify_ (\m -> if m.learn then m { net = learn learnRate e m.net } else m) app.brain

-- | A finished game counts for every neural CPU that played it; what they learned is kept.
rememberGame :: App -> Effect Unit
rememberGame app = do
  bs <- Ref.read app.boards
  let played = length (filter (\b -> b.cpu == Just neuralLevel) bs)
  when (played > 0) do
    m <- Ref.modify (\x -> if x.learn then x { games = x.games + 1 } else x) app.brain
    S.saveBrain m

-- | Send garbage to the current target while a chain lasts, else to a random rival.
attack :: App -> Int -> Int -> Effect Unit
attack app from n = do
  bs <- Ref.read app.boards
  for_ (bs !! from) \me -> do
    let
      rivals = filter (\b -> b.idx /= from && b.alive) bs
      kept = find (\b -> b.idx == me.target) rivals
    tgt <- case kept of
      Just t | me.chain > 1 -> pure (Just t.idx)
      _ | length rivals == 0 -> pure Nothing
      _ -> do
        k <- randomInt 0 (length rivals - 1)
        pure (map _.idx (rivals !! k))
    for_ tgt \t -> do
      modifyBoard app t (\b -> b { pending = b.pending + n })
      modifyBoard app from (_ { target = t })

-- | A move by board i; `rep` marks a key held down.
doInput :: App -> Int -> Action -> Boolean -> Effect Unit
doInput app i act rep = do
  g <- Ref.read app.g
  when (g.running && not g.paused) do
    bs <- Ref.read app.boards
    for_ (bs !! i) \b -> applyStep app i (input act rep b)

-- ---- boards ----

-- | Make fresh boards for the current seats.
build :: App -> Effect Unit
build app = do
  g <- Ref.read app.g
  let
    seats = seatsInPlay g
    keys = assignKeys seats
    idxs = 0 .. (g.players - 1)
  clearBoards
  vs <- for (zip idxs (zip seats keys)) \(Tuple i (Tuple seat k)) ->
    makeBoard (boardLabel g.players i seat k)
  bs <- for (zip idxs seats) \(Tuple i seat) ->
    newBoard i (cpuLevel seat) <$> randomInt 1 2000000000
  Ref.write bs app.boards
  Ref.write vs app.views
  Ref.write (replicate g.players padIdle) app.pads
  Ref.write g { keys = keys } app.g
  -- tapping the first person's board rotates their piece
  firstHuman app >>= \mi -> for_ mi \i -> for_ (vs !! i) \v -> D.onPointerDown v.cvEl do
    gg <- Ref.read app.g
    when gg.running (doInput app i ARotR false)
    pure gg.running
  D.bodyClass "multi" (g.players > 1)
  relayout app

-- ---- flow ----

start :: App -> Effect Unit
start app = do
  A.init
  build app
  g <- Ref.read app.g
  th <- if g.randomTheme then randomInt 0 (length BG.names - 1) else pure g.theme
  Ref.write g { theme = th, running = true, paused = false, elapsed = 0.0, training = false } app.g
  Ref.write [] app.pairs
  ensurePairs app
  env <- envOf app
  bs <- Ref.read app.boards
  for_ bs \b -> applyStep app b.idx (resetBoard env b)
  showPanel NoPanel
  D.byId "pz" >>= (_ `D.setText` "一時停止")
  Music.start app.music app.notify

-- | Move every board on by dt milliseconds.
advance :: App -> Number -> Effect Unit
advance app dt = do
  g <- Ref.read app.g
  when (g.running && not g.paused) do
    Ref.modify_ (\x -> x { elapsed = x.elapsed + dt }) app.g
    ensurePairs app
    env <- envOf app
    n <- length <$> Ref.read app.boards
    for_ (0 .. (n - 1)) \i -> do
      cur <- Ref.read app.boards
      for_ (cur !! i) \b -> when b.alive (applyStep app i (update env dt b))
  -- finished boards keep their particles moving
  when (not g.running && not g.paused) do
    env <- envOf app
    Ref.modify_ (map (\b -> if b.alive then b else (update env dt b { phase = Dead }).b)) app.boards

-- | How a game stands: still going, a lone player's game over, a winner, or a draw.
data Outcome = Going | SoloOver Board | Winner Board | Draw

outcome :: Int -> Array Board -> Outcome
outcome players bs
  | players == 1 = case bs !! 0 of
      Just b | not b.alive -> SoloOver b
      _ -> Going
  | otherwise = case filter _.alive bs of
      [] -> Draw
      [ w ] -> Winner w
      _ -> Going

checkEnd :: App -> Effect Unit
checkEnd app = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  when g.running case outcome g.players bs of
    Going -> pure unit
    SoloOver b -> do
      let hi = if isNothing b.cpu then max g.hi b.score else g.hi
      Ref.write g { running = false, hi = hi } app.g
      S.saveHi hi
      rememberGame app
      showPanel (ResultPanel "ゲームオーバー" ("スコア " <> show b.score <> "　さいだい " <> show b.maxChain <> " 連鎖"))
    Winner w -> do
      Ref.write g { running = false } app.g
      rememberGame app
      withView app w.idx (_ `banner` "かち！")
      modifyBoard app w.idx (_ { phase = Idle, cur = Nothing })
      D.after 900 $ showPanel $ ResultPanel ("P" <> show (w.idx + 1) <> " のかち！")
        (maybe "おめでとう！" (\lv -> "CPU " <> cpuName lv <> " のかち") w.cpu)
    Draw -> do
      Ref.write g { running = false } app.g
      rememberGame app
      showPanel (ResultPanel "ひきわけ" "")

togglePause :: App -> Effect Unit
togglePause app = do
  g <- Ref.read app.g
  when g.running do
    let p = not g.paused
    Ref.write g { paused = p } app.g
    D.byId "pz" >>= (_ `D.setText` (if p then "つづける" else "一時停止"))
    D.byId "pov" >>= (_ `D.setHidden` (not p))
    if p then A.suspend else A.resume

-- | Best chain and high score in the side panel (shown for one player).
updSide :: App -> Effect Unit
updSide app = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  let b0 = bs !! 0
  D.byId "mc" >>= (_ `D.setText` show (fromMaybe 0 (map _.maxChain b0)))
  D.byId "hs" >>= (_ `D.setText` show (max g.hi (if g.players == 1 then fromMaybe 0 (map _.score b0) else 0)))

