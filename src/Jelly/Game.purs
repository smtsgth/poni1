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
  , watch
  ) where

import Prelude

import Data.Array (filter, find, length, mapWithIndex, modifyAt, null, replicate, updateAt, zip, zipWith, (!!), (..))
import Data.Foldable (foldl, for_, traverse_)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Number (pow)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import FFI.Browser as B
import FFI.Worker as W
import Jelly.AI (brainOf, classicPlan, neuralPlan, traits)
import Jelly.App (App, applyTile, ensurePairs, envOf, firstHuman, modifyBoard, padIdle, relayout, ruleOf, seatsInPlay, weightsOf, withView)
import Jelly.Backgrounds (tiles)
import Jelly.Brains (openBrain)
import Jelly.Config (answeredPauseMs, lookAheadWaitMs, neuralLevel, seedMax)
import Jelly.Core (Board, Phase(..))
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Logic (Action(..), Ev(..), Step, Thought, input, newBoard, resetBoard, update, Env)
import Jelly.Music as Music
import Jelly.Players (Seat(..), assignKeys, boardLabel, cpuLevel, cpuName, playerName)
import Jelly.Practice (learnFrom, pausePracticeForPlay, rememberGame)
import Jelly.Records (Replay, emptyTotals)
import Jelly.Records as Records
import Jelly.Replay (finalBoard, finalChains, finalLog, newCursor, newTape, observe, readPairs, step, writePairs)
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
  EvLock _ -> A.beep lockSound
  EvPop _ _ -> pure unit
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
  -- a replay is only shown: nothing is recorded, sent, learnt or judged
  live <- isNothing <$> Ref.read app.watching
  when live $ Ref.modify_ (\ts -> fromMaybe ts (modifyAt i (observe (floor g.elapsed) st.evs st.b) ts)) app.tapes
  for_ st.evs \ev -> do
    -- in a match only people's boards make sounds
    when (isNothing st.b.cpu || g.players == 1) (sfx ev)
    case ev of
      EvAttack n -> when live $ attack app i n
      EvLearn e -> when live $ learnFrom app i e
      EvThink t -> when live $ think app t
      EvLose -> do
        views <- length <$> Ref.read app.views
        when (views > 1) $ withView app i (_ `banner` T.lost)
        when live $ checkEnd app
      _ -> pure unit

-- | A neural CPU's looking ahead is done in a worker, so that the game does not stop for
-- | it; the CPU meanwhile goes by its quick choice and changes its mind when the answer
-- | comes. Without a worker it is done here and now.
think :: App -> Thought -> Effect Unit
think app t = do
  g <- Ref.read app.g
  mw <- thinker app
  if t.lv == neuralLevel then do
    m <- weightsOf app t.idx
    let brain = brainOf g.think m
    case mw of
      Just w -> W.post w $ writeRequest $ Place
        { idx: t.idx, qi: t.qi, think: brain.think, minChain: ruleOf g, explore: brain.explore, seed: t.seed, cur: t.cur, nx: t.nx, grid: t.grid, net: brain.net }
      Nothing -> answer (neuralPlan (ruleOf g) brain t.grid t.cur t.nx t.seed)
  else do
    let tr = traits g.styles t.lv
    case mw of
      Just w -> W.post w $ writeRequest $ Read
        { idx: t.idx, qi: t.qi, minChain: ruleOf g, seed: t.seed, cur: t.cur, nx: t.nx, coming: t.coming, grid: t.grid, traits: tr }
      Nothing -> answer (classicPlan (ruleOf g) tr t.grid t.cur t.nx t.coming t.seed)
  where
  -- (when no placement fits, the quick choice stands)
  answer p = when (p.tries == 0) (settle app { idx: t.idx, qi: t.qi, x: p.x, r: p.r, feat: p.feat })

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
-- | A neural CPU's pause is then cut short to `answeredPauseMs`: it had been holding still
-- | for this answer. A hand-made one waits out what is left of its own pause.
settle :: App -> Placed -> Effect Unit
settle app p = do
  g <- Ref.read app.g
  modifyBoard app p.idx \b -> case b.ai of
    Just a | b.qi == p.qi && b.alive ->
      let
        lv = fromMaybe 0 b.cpu
        left
          | lv == neuralLevel = answeredPauseMs
          | g.quick = 0.0
          | otherwise = max 0.0 ((traits g.styles lv).delay + g.wait - (a.t + lookAheadWaitMs))
      in
        b { ai = Just a { x = p.x, r = p.r, feat = p.feat, t = max a.t (-left) }, aim = map (_ { feat = p.feat }) b.aim }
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
  live <- isNothing <$> Ref.read app.watching
  when (live && g.running && not g.paused) do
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
  names <- for (zip idxs (zip seats keys)) \(Tuple i (Tuple seat k)) -> do
    name <- cpuNameAt app i (cpuLevel seat)
    pure (boardLabel g.players i name k)
  Ref.write (map newTape names) app.tapes
  Ref.write Nothing app.watching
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
  D.bodyClass "watching" false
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
  watching <- Ref.read app.watching
  for_ watching \w -> when (g.running && not g.paused) do
    for_ (1 .. w.speed) \_ -> replayFrame app dt
  when (isNothing watching && g.running && not g.paused) do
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

-- ---- replays ----

-- | Show a kept game: boards of its own, its queue of pairs, and no one at the keys.
watch :: App -> Replay -> Effect Unit
watch app replay = do
  A.init
  g <- Ref.read app.g
  clearBoards
  let logs = mapWithIndex Tuple replay.boards
  vs <- for logs \(Tuple _ log) -> makeBoard log.name
  Ref.write (map (\(Tuple i _) -> newBoard i Nothing (i + 1)) logs) app.boards
  Ref.write vs app.views
  Ref.write (replicate (length logs) padIdle) app.pads
  Ref.write [] app.tapes
  Ref.write (readPairs replay.pairs) app.pairs
  Ref.write (Just { replay, cursors: map (const newCursor) logs, speed: 1 }) app.watching
  th <- if g.randomTheme then randomInt 0 (length tiles - 1) else pure g.theme
  Ref.write g { theme = th, running = true, paused = false, elapsed = 0.0 } app.g
  D.bodyClass "multi" (length logs > 1)
  D.bodyClass "watching" true
  applyTile app
  relayout app
  pausePracticeForPlay app
  bs <- Ref.read app.boards
  for_ bs \b -> replayEnv app replay b.idx >>= \env -> applyStep app b.idx (resetBoard env b)
  showPanel NoPanel
  D.setTextId Id.pause T.pause
  Music.start app.music app.notify

-- | The surroundings of a replayed board: those of the game it was.
replayEnv :: App -> Replay -> Int -> Effect Env
replayEnv app replay i = do
  env <- envOf app i
  pure env { players = length replay.boards, pop = toNumber replay.pop, drop = toNumber replay.drop, minChain = replay.minChain, rivals = [] }

-- | Move the replay on by dt milliseconds.
replayFrame :: App -> Number -> Effect Unit
replayFrame app dt = do
  Ref.modify_ (\x -> x { elapsed = x.elapsed + dt }) app.g
  ensurePairs app
  now <- floor <<< _.elapsed <$> Ref.read app.g
  Ref.read app.watching >>= traverse_ \w -> do
    for_ (mapWithIndex Tuple w.replay.boards) \(Tuple i log) -> do
      env <- replayEnv app w.replay i
      bs <- Ref.read app.boards
      cursors <- maybe w.cursors _.cursors <$> Ref.read app.watching
      for_ (bs !! i) \b -> for_ (cursors !! i) \cursor -> do
        let r = step env dt now log cursor b
        Ref.modify_ (map \o -> o { cursors = fromMaybe o.cursors (updateAt i r.cursor o.cursors) }) app.watching
        applyStep app i r.s
    when (now >= w.replay.length) do
      Ref.modify_ (_ { running = false }) app.g
      for_ (mapWithIndex Tuple w.replay.boards) \(Tuple i log) -> do
        modifyBoard app i (finalBoard log)
        withView app i (_ `banner` T.replayEnd)

-- | Keep a finished game in the records (only people's boards count). `winner` is the board
-- | that won a match, if one did.
keepRecords :: App -> Maybe Int -> Effect Unit
keepRecords app winner = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  tapes <- Ref.read app.tapes
  pairs <- Ref.read app.pairs
  date <- B.today
  let
    people = filter (\(Tuple b _) -> isNothing b.cpu) (zip bs tapes)
    entry (Tuple b t) =
      { replay: 0, board: b.idx, date, players: g.players
      , result: if g.players == 1 then 0 else case winner of
          Just w -> if w == b.idx then 1 else -1
          Nothing -> 0
      , score: b.score, chain: b.maxChain, sent: t.sent, big: t.big, groups: t.groups
      , popped: t.popped, clears: t.clears, secs: floor (g.elapsed / 1000.0)
      }
    counted = foldl (\sum (Tuple _ t) -> zipWith (+) sum (finalChains t)) emptyTotals.chains people
  unless (null people) $ Records.add (map entry people) counted
    { id: 0, length: floor g.elapsed, minChain: ruleOf g, pop: floor g.pop, drop: floor g.drop, pairs: writePairs pairs, boards: zipWith finalLog bs tapes }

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
      keepRecords app Nothing
      showPanel (ResultPanel T.gameOver (T.soloResult b.score b.maxChain))
    Winner w -> do
      finish app g.hi
      keepRecords app (Just w.idx)
      withView app w.idx (_ `banner` T.won)
      modifyBoard app w.idx (_ { phase = Idle, cur = Nothing })
      name <- cpuNameAt app w.idx w.cpu
      D.after resultDelayMs $ showPanel $ ResultPanel (T.winner (playerName w.idx))
        (maybe T.congratulations T.cpuWon name
          <> T.longestChains (map (\x -> { player: playerName x.idx, chain: x.maxChain }) bs))
    Draw -> do
      finish app g.hi
      keepRecords app Nothing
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

