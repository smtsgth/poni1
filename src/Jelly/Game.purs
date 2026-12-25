-- | Game flow: building boards, starting, moves and their effects, and the end.
-- |
-- | The rules of one board are pure (`Jelly.Logic`); this module is the glue that runs
-- | them against the mutable state in `App`:
-- |   * `start` builds the boards and gives each its first pair.
-- |   * `advance` is called every animation frame with the elapsed milliseconds; it
-- |     updates each living board with `Logic.update`.
-- |   * `applyStep` stores the new board and reacts to its events: sound, sending garbage
-- |     to rivals (`attack`), teaching the neural CPU (`learnFrom`), asking a worker to
-- |     think ahead (`think`), and checking whether the game is over (`checkEnd`).
-- |   * `doInput` handles a key or tap of a person.
module Jelly.Game
  ( build, start, advance, togglePause
  , doInput
  , updSide
  ) where

import Prelude

import Data.Array (filter, find, length, replicate, updateAt, zip, (!!), (..))
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Number (pow)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import FFI.Worker as W
import Jelly.AI (brainOf, neuralPlan)
import Jelly.App (App, applyTile, ensurePairs, envOf, firstHuman, modifyBoard, padIdle, relayout, ruleOf, seatsInPlay, weightsOf, withView)
import Jelly.Backgrounds (tiles)
import Jelly.Brains (openBrain)
import Jelly.Config (answeredPauseMs, neuralLevel, seedMax)
import Jelly.Core (Board, Phase(..))
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Logic (Action(..), Ev(..), Step, Thought, input, newBoard, resetBoard, update)
import Jelly.Music as Music
import Jelly.Players (Seat(..), assignKeys, boardLabel, cpuLevel, cpuName, playerName)
import Jelly.Practice (learnFrom, pausePracticeForPlay, rememberGame)
import Jelly.Protocol (Placed, Request(..), readPlaced, workerScript, writeRequest)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.SoundMix (chainBaseHz, chainChord, chainNote, chainNoteGapMs, chainRise, garbageSound, lockSound, loseSound, moveSound, turnSound)
import Jelly.Text as T
import Jelly.View (Panel(..), banner, clearBoards, makeBoard, showPanel, placeSettings)

-- ---- events ----

-- | The sound each event makes. In a chain, the pitch rises with its length.
sfx :: Ev -> Effect Unit
sfx = case _ of
  EvMove -> A.beep moveSound
  EvRotate -> A.beep turnSound
  EvLock -> A.beep lockSound
  EvChain c -> for_ (zip chainChord (map (_ * chainNoteGapMs) (0 .. (length chainChord - 1)))) \(Tuple st ms) ->
    D.after ms (A.beep (chainNote (chainBaseHz * pow 2.0 (toNumber (st + c * chainRise) / 12.0))))
  EvGarbage -> A.beep garbageSound
  EvLose -> A.beep loseSound
  EvAttack _ -> pure unit
  EvLearn _ -> pure unit
  EvThink _ -> pure unit

-- | How long after the last board is lost the winner's result is shown (ms).
resultDelayMs :: Int
resultDelayMs = 900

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
      EvLearn e -> learnFrom app i e
      EvThink t -> think app t
      EvLose -> do
        when (g.players > 1) $ withView app i (_ `banner` T.lost)
        checkEnd app
      _ -> pure unit

-- | A neural CPU's looking ahead is done in a worker, so that the game does not stop for
-- | it; the CPU meanwhile goes by its quick choice and changes its mind when the answer
-- | comes. Without a worker it is done here and now.
think :: App -> Thought -> Effect Unit
think app t = do
  g <- Ref.read app.g
  m <- weightsOf app t.idx
  mw <- thinker app
  let brain = brainOf g.think m
  case mw of
    Just w -> W.post w $ writeRequest $ Place
      { idx: t.idx, qi: t.qi, think: brain.think, minChain: ruleOf g, explore: brain.explore, seed: t.seed, cur: t.cur, nx: t.nx, grid: t.grid, net: brain.net }
    Nothing -> do
      let p = neuralPlan (ruleOf g) brain t.grid t.cur t.nx t.seed
      -- (when no placement fits, the quick choice stands)
      when (p.tries == 0) (settle app { idx: t.idx, qi: t.qi, x: p.x, r: p.r, feat: p.feat })

-- | The worker that looks ahead, started when it is first needed (Nothing: there is none).
thinker :: App -> Effect (Maybe W.Worker)
thinker app = Ref.read app.thinker >>= case _ of
  Just w -> pure w
  Nothing -> do
    w <- W.spawn workerScript
    for_ w \x -> W.onMessage x \msg -> for_ (readPlaced msg) (settle app)
    Ref.write (Just w) app.thinker
    pure w

-- | Aim for the placement thought out ahead, if that board is still on the same pair
-- | (`qi` is the board's pair counter; an answer for an older pair is thrown away).
-- | The CPU's pause is cut short to `answeredPauseMs`: it had been holding still for this answer.
settle :: App -> Placed -> Effect Unit
settle app p = modifyBoard app p.idx \b -> case b.ai of
  Just a | b.qi == p.qi && b.alive -> b { ai = Just a { x = p.x, r = p.r, feat = p.feat, t = max a.t (-answeredPauseMs) }, aim = map (_ { feat = p.feat }) b.aim }
  _ -> b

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

-- | Make fresh boards for the current seats: one canvas and one board per player, with
-- | a random seed each (for garbage placement and the CPU's choices), the key assignment
-- | and a tap on the first person's board that turns their pair.
build :: App -> Effect Unit
build app = do
  g <- Ref.read app.g
  let
    seats = seatsInPlay g
    keys = assignKeys seats
    idxs = 0 .. (g.players - 1)
  chosen <- for (zip seats g.weights) \(Tuple seat w) -> case w of
    Just id | seat == Cpu neuralLevel -> map (_ { learn = false }) <$> openBrain id
    _ -> pure Nothing
  Ref.write chosen app.chosen
  clearBoards
  vs <- for (zip idxs (zip seats keys)) \(Tuple i (Tuple seat k)) -> do
    name <- cpuNameAt app i (cpuLevel seat)
    makeBoard (boardLabel g.players i name k)
  bs <- for (zip idxs seats) \(Tuple i seat) ->
    newBoard i (cpuLevel seat) <$> randomInt 1 seedMax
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
  applyTile app
  relayout app

-- | What the CPU of level `lv` at board `i` is called: by its strength, or by the name of the
-- | weights if its seat has chosen some (Nothing: a person).
cpuNameAt :: App -> Int -> Maybe Int -> Effect (Maybe String)
cpuNameAt app i lv = do
  chosen <- Ref.read app.chosen
  pure (map (\l -> maybe (cpuName l) _.name (join (chosen !! i))) lv)

-- ---- flow ----

-- | Begin a game: new boards, a random background if chosen, the shared sequence of pairs
-- | (every board draws the same pairs in the same order, so a battle is fair), then music.
start :: App -> Effect Unit
start app = do
  A.init
  build app
  g <- Ref.read app.g
  th <- if g.randomTheme then randomInt 0 (length tiles - 1) else pure g.theme
  Ref.write g { theme = th, running = true, paused = false, elapsed = 0.0 } app.g
  applyTile app
  pausePracticeForPlay app
  Ref.write [] app.pairs
  ensurePairs app
  bs <- Ref.read app.boards
  for_ bs \b -> envOf app b.idx >>= \env -> applyStep app b.idx (resetBoard env b)
  showPanel NoPanel
  D.setTextId Id.pause T.pause
  Music.start app.music app.notify

-- | Move every board on by dt milliseconds (not while paused). After the game ends the
-- | lost boards are still updated so that their particles finish.
advance :: App -> Number -> Effect Unit
advance app dt = do
  g <- Ref.read app.g
  when (g.running && not g.paused) do
    Ref.modify_ (\x -> x { elapsed = x.elapsed + dt }) app.g
    ensurePairs app
    n <- length <$> Ref.read app.boards
    for_ (0 .. (n - 1)) \i -> do
      env <- envOf app i
      cur <- Ref.read app.boards
      for_ (cur !! i) \b -> when b.alive (applyStep app i (update env dt b))
  -- finished boards keep their particles moving
  when (not g.running && not g.paused) do
    env <- envOf app 0
    Ref.modify_ (map (\b -> if b.alive then b else (update env dt b { phase = Dead }).b)) app.boards

-- | How a game stands: still going, a lone player's game over, a winner, or a draw.
data Outcome = Going | SoloOver Board | Winner Board | Draw

-- | Alone, the game ends when the board is lost. In a match it ends when at most one
-- | board is left alive (none left: a draw).
outcome :: Int -> Array Board -> Outcome
outcome players bs
  | players == 1 = case bs !! 0 of
      Just b | not b.alive -> SoloOver b
      _ -> Going
  | otherwise = case filter _.alive bs of
      [] -> Draw
      [ w ] -> Winner w
      _ -> Going

-- | Stop the game and remember what the neural CPU saw; `hi` is the high score to keep.
finish :: App -> Int -> Effect Unit
finish app hi = do
  Ref.modify_ (_ { running = false, hi = hi }) app.g
  rememberGame app

-- | Called when a board loses: show the result, and keep the high score (people only,
-- | not CPUs). In a match the result also lists every board's best chain.
checkEnd :: App -> Effect Unit
checkEnd app = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  when g.running case outcome g.players bs of
    Going -> pure unit
    SoloOver b -> do
      let hi = if isNothing b.cpu then max g.hi b.score else g.hi
      finish app hi
      S.save S.hiChoice hi
      showPanel (ResultPanel T.gameOver (T.soloResult b.score b.maxChain))
    Winner w -> do
      finish app g.hi
      withView app w.idx (_ `banner` T.won)
      modifyBoard app w.idx (_ { phase = Idle, cur = Nothing })
      name <- cpuNameAt app w.idx w.cpu
      D.after resultDelayMs $ showPanel $ ResultPanel (T.winner (playerName w.idx))
        (maybe T.congratulations T.cpuWon name
          <> T.longestChains (map (\x -> { player: playerName x.idx, chain: x.maxChain }) bs))
    Draw -> do
      finish app g.hi
      showPanel (ResultPanel T.draw "")

togglePause :: App -> Effect Unit
togglePause app = do
  g <- Ref.read app.g
  when g.running do
    let p = not g.paused
    Ref.write g { paused = p } app.g
    D.setTextId Id.pause (if p then T.resume else T.pause)
    D.setHiddenId Id.pauseOverlay (not p)
    placeSettings p
    if p then A.suspend else A.resume

-- | Best chain and high score in the side panel (shown for one player).
updSide :: App -> Effect Unit
updSide app = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  let b0 = bs !! 0
  D.setTextId Id.bestChain (show (fromMaybe 0 (map _.maxChain b0)))
  D.setTextId Id.highScore (show (max g.hi (if g.players == 1 then fromMaybe 0 (map _.score b0) else 0)))

