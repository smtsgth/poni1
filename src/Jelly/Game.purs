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
  , watch
  ) where

import Prelude

import Data.Array (cons, filter, length, mapWithIndex, replicate, zip, zipWith, (!!), (..))
import Data.Foldable (foldl, for_, traverse_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import FFI.Browser as B
import FFI.Worker as W
import Jelly.AI (brainOf, classicPlan, neuralPlan, traits)
import Jelly.App (App, cpuNameAt, ensurePairs, envOf, forFirstHuman, loadOwn, modifyBoard, padReleased, randomTheme, refresh, relayout, ruleOf, seatsInPlay, stylesOf, weightsOf, withView)
import Jelly.Config (strongTraits, answeredPauseMs, lookAheadWaitMs, neuralLevel, seedMax)
import Jelly.Core (Board, Phase(..), changeAt, setAt)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Logic (Action(..), Env, Ev(..), Step, Thought, input, newBoard, resetBoard, send, targetOf, update)
import Jelly.Look (replayEndMs, resultDelayMs)
import Jelly.Music as Music
import Jelly.Players (assignKeys, boardLabel, cpuLevel, playerName)
import Jelly.Practice (learnFrom, pausePracticeForPlay, rememberGame)
import Jelly.Records (Replay, emptyTotals)
import Jelly.Records as Records
import Jelly.Replay (finalBoard, finalChains, finalLog, newCursor, newTape, observe, readQueue, step, writeQueues)
import Jelly.Protocol (Placed, Request(..), readPlaced, workerScript, writeRequest)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.SoundMix (chainBaseHz, chainChord, chainNote, chainNoteGapMs, chainRise, garbageSound, lockSound, loseSound, moveSound, turnSound)
import Jelly.Text as T
import Jelly.View (BoardView, Panel(..), banner, clearBoards, makeBoard, showPanel, placeSettings)
import Jelly.Widgets (choose)

-- ---- events ----

-- | The sound each event makes. In a chain, the pitch rises with its length.
sfx :: Ev -> Effect Unit
sfx = case _ of
  EvMove -> A.beep moveSound
  EvRotate -> A.beep turnSound
  EvLock _ -> A.beep lockSound
  EvPop _ _ -> pure unit
  -- a chord one note after the other, higher with every link
  EvChain c -> forWithIndex_ chainChord \k st ->
    D.after (k * chainNoteGapMs) (A.beep (chainNote (chainBaseHz * A.semitones (st + c * chainRise))))
  EvGarbage -> A.beep garbageSound
  EvLose -> A.beep loseSound
  EvAttack _ -> pure unit
  EvLearn _ -> pure unit
  EvThink _ -> pure unit

-- | Store a board's new state and act on its events.
applyStep :: App -> Int -> Step -> Effect Unit
applyStep app i st = do
  Ref.modify_ (setAt i st.b) app.boards
  g <- Ref.read app.g
  -- a replay is only shown: nothing is recorded, sent, learnt or judged
  live <- isNothing <$> Ref.read app.watching
  when live $ Ref.modify_ (changeAt i (observe (floor g.elapsed) st.evs st.b)) app.tapes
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

-- | The looking ahead of a neural CPU, or of an ordinary one that reads far, is done in a worker,
-- | so that the game does not stop for it; the CPU meanwhile goes by its quick choice and changes
-- | its mind when the answer
-- | comes. Without a worker it is done here and now.
think :: App -> Thought -> Effect Unit
think app t = do
  g <- Ref.read app.g
  mw <- thinker app
  -- the request for a worker, and the same thinking to be done here if there is none
  if t.deep && isJust mw then
    decide mw (Search { idx: t.idx, qi: t.qi, minChain: ruleOf g, cur: t.cur, later: cons t.nx t.coming, grid: t.grid })
      -- (never used: there is a worker; without one the teacher's way below is taken instead,
      -- as this search would hold up the game)
      \_ -> classicPlan (ruleOf g) strongTraits t.grid t.cur t.nx t.coming t.seed
  else if t.lv == neuralLevel then do
    m <- weightsOf app t.idx
    let brain = brainOf g.think m
    decide mw
      ( Place
          { idx: t.idx, qi: t.qi, think: brain.think, minChain: ruleOf g, explore: brain.explore, seed: t.seed
          , cur: t.cur, nx: t.nx, grid: t.grid, net: brain.net
          }
      )
      \_ -> neuralPlan (ruleOf g) brain t.grid t.cur t.nx t.seed
  else do
    styles <- stylesOf app t.idx
    let tr = traits styles t.lv
    decide mw
      (Read { idx: t.idx, qi: t.qi, minChain: ruleOf g, seed: t.seed, cur: t.cur, nx: t.nx, coming: t.coming, grid: t.grid, traits: tr })
      \_ -> classicPlan (ruleOf g) tr t.grid t.cur t.nx t.coming t.seed
  where
  -- ask the worker, or plan here if there is none
  decide mw request plan = case mw of
    Just w -> W.post w (writeRequest request)
    Nothing -> do
      let p = plan unit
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
-- | A neural CPU's pause is then cut short to `answeredPauseMs`: it had been holding still
-- | for this answer. A hand-made one waits out what is left of its own pause.
settle :: App -> Placed -> Effect Unit
settle app p = do
  g <- Ref.read app.g
  styles <- stylesOf app p.idx
  modifyBoard app p.idx \b -> case b.ai of
    Just a | b.qi == p.qi && b.alive ->
      let
        lv = fromMaybe 0 b.cpu
        -- how much longer the CPU waits before it moves: its clock counts up from minus this
        left
          | lv == neuralLevel = answeredPauseMs
          | g.quick = 0.0
          | otherwise = max 0.0 ((traits styles lv).delay + g.wait - (a.t + lookAheadWaitMs))
      in
        b { ai = Just a { x = p.x, r = p.r, feat = p.feat, t = max a.t (-left) }, aim = map (_ { feat = p.feat }) b.aim }
    _ -> b

-- | Send garbage to the current target while a chain lasts, else to a random rival.
attack :: App -> Int -> Int -> Effect Unit
attack app from n = do
  target <- Ref.read app.boards >>= targetOf (\rivals -> randomInt 0 (rivals - 1)) from
  for_ target \to -> Ref.modify_ (send from to n) app.boards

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
  loadOwn app
  clearBoards
  -- what stands above each board: who plays there and with which keys
  labels <- for (zip idxs (zip seats keys)) \(Tuple i (Tuple seat k)) -> do
    name <- traverse (cpuNameAt app i) (cpuLevel seat)
    pure (boardLabel g.players i name k)
  vs <- for labels makeBoard
  bs <- for (zip idxs seats) \(Tuple i seat) ->
    -- (a seed of its own for each board)
    newBoard i (cpuLevel seat) <$> randomInt 1 seedMax
  -- every game is recorded from its first moment, and is no replay
  Ref.write (map newTape labels) app.tapes
  Ref.write Nothing app.watching
  Ref.write g { keys = keys } app.g
  setOut app bs vs
  -- tapping the first person's board rotates their piece
  forFirstHuman app \i -> withView app i \v -> D.onPointerDown v.board.el do
    now <- Ref.read app.g
    when now.running (doInput app i ARotR false)
    pure now.running

-- | Put boards and their parts of the page in place, those of a game or of a replay.
setOut :: App -> Array Board -> Array BoardView -> Effect Unit
setOut app bs vs = do
  Ref.write bs app.boards
  Ref.write vs app.views
  Ref.write (replicate (length bs) padReleased) app.pads
  watching <- isJust <$> Ref.read app.watching
  D.bodyClass "multi" (length bs > 1)
  D.bodyClass "watching" watching
  D.setHiddenId Id.speedBox (not watching)
  relayout app

-- ---- flow ----

-- | Begin a game: new boards and a queue of pairs for each.
start :: App -> Effect Unit
start app = do
  A.init
  build app
  Ref.write [] app.pairs
  ensurePairs app
  begin app (envOf app)

-- | Set the boards going, each in the surroundings that `env` gives it: a random background if
-- | chosen, the first pairs, then music.
begin :: App -> (Int -> Effect Env) -> Effect Unit
begin app env = do
  g <- Ref.read app.g
  th <- if g.randomTheme then randomTheme else pure g.theme
  Ref.write g { theme = th, running = true, paused = false, elapsed = 0.0 } app.g
  pausePracticeForPlay app
  bs <- Ref.read app.boards
  for_ bs \b -> env b.idx >>= \e -> applyStep app b.idx (resetBoard e b)
  showPanel NoPanel
  D.setTextId Id.pause T.pause
  Music.start app.music
  -- the page follows at once
  refresh app

-- | Move every board on by dt milliseconds (not while paused). After the game ends the
-- | lost boards are still updated so that their particles finish.
advance :: App -> Number -> Effect Unit
advance app dt = do
  g <- Ref.read app.g
  watching <- Ref.read app.watching
  unless g.paused case watching of
    -- no game: only what still flies over the lost boards
    _ | not g.running -> do
      env <- envOf app 0
      Ref.modify_ (map (\b -> if b.alive then b else (update env dt b { phase = Dead }).b)) app.boards
    -- a replay, at double speed two steps a frame and so on
    Just w -> for_ (1 .. w.speed) \_ -> replayFrame app dt
    Nothing -> do
      passTime app dt
      -- a game: the boards take their turn one after the other
      n <- length <$> Ref.read app.boards
      for_ (0 .. (n - 1)) \i -> do
        env <- envOf app i
        -- (the boards before this one may just have sent it something)
        now <- Ref.read app.boards
        for_ (now !! i) \b -> when b.alive (applyStep app i (update env dt b))

-- | The clock of the game, live or shown again, and the pairs that will be needed.
passTime :: App -> Number -> Effect Unit
passTime app dt = do
  Ref.modify_ (\x -> x { elapsed = x.elapsed + dt }) app.g
  ensurePairs app

-- ---- replays ----

-- | Show a kept game: boards of its own, their queues of pairs, and no one at the keys. `after`
-- | is done when it has ended, unless it was left before.
watch :: App -> Effect Unit -> Replay -> Effect Unit
watch app after replay = do
  A.init
  clearBoards
  vs <- for replay.boards (makeBoard <<< _.name)
  Ref.write [] app.tapes
  Ref.write (mapWithIndex (\i _ -> readQueue i replay.pairs) replay.boards) app.pairs
  Ref.write (Just { replay, cursors: map (const newCursor) replay.boards, speed: 1, after }) app.watching
  setOut app (mapWithIndex (\i _ -> newBoard i Nothing (i + 1)) replay.boards) vs
  begin app (replayEnv app replay)

-- | The surroundings of a replayed board: those of the game it was.
replayEnv :: App -> Replay -> Int -> Effect Env
replayEnv app replay i = do
  env <- envOf app i
  pure env { players = length replay.boards, pop = toNumber replay.pop, drop = toNumber replay.drop, minChain = replay.minChain, rivals = [] }

-- | Move the replay on by dt milliseconds.
replayFrame :: App -> Number -> Effect Unit
replayFrame app dt = do
  passTime app dt
  now <- floor <<< _.elapsed <$> Ref.read app.g
  Ref.read app.watching >>= traverse_ \w -> do
    forWithIndex_ w.replay.boards \i log -> do
      env <- replayEnv app w.replay i
      bs <- Ref.read app.boards
      cursors <- maybe w.cursors _.cursors <$> Ref.read app.watching
      for_ (bs !! i) \b -> for_ (cursors !! i) \cursor -> do
        -- (the boards take their turn one after the other, as in the game)
        let r = step env dt now log cursor b
        Ref.modify_ (map \o -> o { cursors = setAt i r.cursor o.cursors }) app.watching
        applyStep app i r.s
    when (now >= w.replay.length) (endReplay app w.replay)

-- | The end of a replay: every board as the game left it, then what is to follow once that has
-- | been seen, unless another game has been started meanwhile.
endReplay :: App -> Replay -> Effect Unit
endReplay app replay = do
  Ref.modify_ (_ { running = false }) app.g
  forWithIndex_ replay.boards \i log -> do
    modifyBoard app i (finalBoard log)
    withView app i (_ `banner` T.replayEnd)
  D.after replayEndMs do
    g <- Ref.read app.g
    watching <- Ref.read app.watching
    unless g.running (for_ watching _.after)

-- | Keep a finished game in the records, those of people and those of CPUs. `winner` is the board
-- | that won a match, if one did.
keepRecords :: App -> Maybe Int -> Effect Unit
keepRecords app winner = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  tapes <- Ref.read app.tapes
  pairs <- Ref.read app.pairs
  date <- B.today
  let
    -- what one board did, as a line of the records: `b` how it ended, `t` what was counted on
    -- the way. `result` is 1 for won, -1 for lost and 0 for alone or a draw
    entry (Tuple b t) name =
      { replay: 0, board: b.idx, name, date, players: g.players
      , result: if g.players == 1 then 0 else maybe 0 (\w -> if w == b.idx then 1 else -1) winner
      , score: b.score, chain: b.maxChain, sent: t.sent, big: t.big, groups: t.groups
      , popped: t.popped, clears: t.clears, secs: floor (g.elapsed / 1000.0)
      }
    -- the entries of one kind of player, and how many chains of each length they made in all
    playedBy isTheirs = do
      let theirs = filter (\(Tuple b _) -> isTheirs b) (zip bs tapes)
      -- (a person's board needs no name: whose it was is plain)
      entries <- for theirs \x@(Tuple b _) -> entry x <<< fromMaybe "" <$> traverse (cpuNameAt app b.idx) b.cpu
      pure { entries, chains: foldl (\sum (Tuple _ t) -> zipWith (+) sum (finalChains t)) emptyTotals.chains theirs }
  people <- playedBy (isNothing <<< _.cpu)
  cpus <- playedBy (isJust <<< _.cpu)
  -- the replay goes with them: the rules it was played by, the pairs, and each board's moves
  Records.add { people, cpus }
    { id: 0, length: floor g.elapsed, minChain: ruleOf g, pop: floor g.pop, drop: floor g.drop
    , pairs: writeQueues pairs, boards: zipWith finalLog bs tapes
    }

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

-- | Stop the game and keep what is to be kept of it: what the neural CPU learned, and the results
-- | (`winner` is the board that won, if one did).
finish :: App -> Maybe Int -> Effect Unit
finish app winner = do
  Ref.modify_ (_ { running = false }) app.g
  rememberGame app
  keepRecords app winner

-- | Called when a board loses: show the result, and keep the high score (people only,
-- | not CPUs). In a match the result also lists every board's best chain.
checkEnd :: App -> Effect Unit
checkEnd app = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  when g.running case outcome g.players bs of
    Going -> pure unit
    SoloOver b -> do
      -- (a CPU that plays alone sets no high score)
      when (isNothing b.cpu) $ choose @"hi" app S.hiChoice (max g.hi b.score)
      finish app Nothing
      showPanel (ResultPanel T.gameOver (T.soloResult b.score b.maxChain))
    Winner w -> do
      finish app (Just w.idx)
      withView app w.idx (_ `banner` T.won)
      -- the winner's pair goes, and the word stays to be read for a moment before the result
      modifyBoard app w.idx (_ { phase = Idle, cur = Nothing })
      name <- traverse (cpuNameAt app w.idx) w.cpu
      D.after resultDelayMs $ showPanel $ ResultPanel (T.winner (playerName w.idx))
        (maybe T.congratulations T.cpuWon name
          <> T.longestChains (map (\x -> { player: playerName x.idx, chain: x.maxChain }) bs))
    Draw -> do
      finish app Nothing
      showPanel (ResultPanel T.draw "")

-- | Pause a running game or let it go on: the overlay with the settings, the button's word and
-- | the sound follow.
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
