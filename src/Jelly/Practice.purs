-- | The neural CPU's weights in use, and how they are taught.
-- |
-- | `app.brain` holds the weights on the card, which a neural CPU plays with unless its seat has
-- | chosen others. The first part of this module changes them, saves them (`Jelly.Brains`) and
-- | shows them. They learn in three ways (those chosen by a seat do not learn):
-- |
-- |   * from play, while that setting is on (`learnFrom`, `rememberGame`);
-- |   * by practice against themselves (`practice`): CPUs that share the network play each
-- |     other, and it is trained by temporal-difference learning as they go (`Jelly.Train`);
-- |   * from the teacher (`imitate`): the workers let two teachers play and send back what the
-- |     teacher thinks of the boards, and the page fits the network to that.
-- |
-- | Practice and imitation share one engine (`run`), described by a `Job`. It starts one
-- | worker per processor and keeps each busy (`drive`): a worker is sent a request with a seed
-- | and the network as it is now, plays one game and answers. Each game of self-play changes
-- | its own copy of the network, so only its change is added to the network in use
-- | (`Net.addChange`), and games played side by side do not undo one another. (Imitation was
-- | unstable that way, which is why the page does its fitting, one game at a time.) Where
-- | workers are not allowed (a page opened from a file), self-play is played on the page, in
-- | slices (`onPage`), and imitation stops with a message.
module Jelly.Practice
  -- the weights in use
  ( renderBrain, offerWeights, keep, useBrain, useNew, freshId, learnFrom, rememberGame
  -- practice
  , progress, practice, imitate, endPractice, pausePracticeForPlay
  ) where

import Prelude

import Data.Array (any, cons, elem, filter, length, mapMaybe, mapWithIndex, null, takeEnd, zip, (!!), (..))
import Data.Foldable (for_, maximum, traverse_)
import Data.Int (ceil, fromString, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as Number
import Data.Traversable (for, sequence)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import FFI.Browser as B
import FFI.Worker as W
import Jelly.AI (Memory, learn, learnRate)
import Jelly.App (App, playsCard, seatsInPlay)
import Jelly.Brains (builtinId, learnSetting, newBrain, openBrain, saveSlot, setCurrent, slots)
import Jelly.Config (neuralLevel, seedMax)
import Jelly.Core (Experience)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Players (Seat(..))
import Jelly.Protocol (Request(..), readLessons, readPlayed, readTried, workerScript, writeRequest)
import Jelly.Text as T
import Jelly.Train (SelfPlay, finished, fitValues, newSelfPlay, scores, tick, valueError)

-- ---- the weights in use ----

-- | Show the weights in use on their card and the state of its buttons; while practice runs,
-- | what must not be used meanwhile is hidden.
renderBrain :: App -> Effect Unit
renderBrain app = do
  m <- Ref.read app.brain
  g <- Ref.read app.g
  D.setTextId Id.nnStat (T.learnedGames m.games)
  -- the built-in weights are never changed, so what would change them is off or hidden
  let fixed = m.id == builtinId
  D.setPressedId Id.nnLearn m.learn
  D.setTextId Id.nnLearn (T.learnButton { fixed, learn: m.learn })
  -- the saved brains, the one in use, and its name
  stored <- slots
  -- a brain nobody has saved yet still appears in the list
  let saved = if any (\s -> s.id == m.id) stored then stored else stored <> [ { id: m.id, name: m.name, games: m.games } ]
  sel <- D.byId Id.nnSlot
  D.setOptions sel (map (\s -> { value: show s.id, label: T.slotChoice s.name s.games }) saved)
  D.setValue sel (show m.id)
  D.byId Id.nnName >>= (_ `D.setValue` m.name)
  for_ [ Id.nnSlot, Id.nnNew, Id.nnCopy, Id.nnFiles, Id.nnTrain, Id.nnImitate, Id.nnCount, Id.nnPracticeSizes ] \id -> D.setHiddenId id g.training
  for_ [ Id.nnName, Id.nnDelete, Id.nnReset ] \id -> D.setHiddenId id (g.training || fixed)
  for_ [ Id.nnLive, Id.nnStop ] \id -> D.setHiddenId id (not g.training)

-- | Offer the saved weights in the menu of each seat that a neural CPU has (`Jelly.Setup` makes
-- | the menus). The first choice there is to go by the card, whatever weights it holds.
offerWeights :: App -> Effect Unit
offerWeights app = do
  m <- Ref.read app.brain
  g <- Ref.read app.g
  stored <- slots
  let
    known w = any (\s -> Just s.id == w) stored
    -- the card's own weights may have played more games than were last stored
    games s = if s.id == m.id then m.games else s.games
    options = cons { value: "", label: T.weightsOnCard m.name m.games } (map (\s -> { value: show s.id, label: T.slotChoice s.name (games s) }) stored)
  for_ (zip (seatsInPlay g) (mapWithIndex Tuple g.weights)) \(Tuple seat (Tuple i w)) -> when (seat == Cpu neuralLevel) do
    sel <- D.byId (Id.seatWeights i)
    D.setOptions sel options
    D.setValue sel (if known w then maybe "" show w else "")

-- | Change the weights in use, save them and show them.
keep :: App -> (Memory -> Memory) -> Effect Unit
keep app f = do
  m <- Ref.modify f app.brain
  saveSlot m
  renderBrain app

-- | Switch to a saved brain.
useBrain :: App -> Int -> Effect Unit
useBrain app id = do
  loaded <- openBrain id
  for_ loaded \m -> do
    setCurrent id
    Ref.write m app.brain
    renderBrain app
    offerWeights app

-- | Save a new brain and switch to it.
useNew :: App -> Memory -> Effect Unit
useNew app m = do
  saveSlot m
  setCurrent m.id
  Ref.write m app.brain
  renderBrain app
  offerWeights app

-- | The next unused slot number.
freshId :: Effect Int
freshId = do
  all' <- slots
  pure (1 + fromMaybe 0 (maximum (map _.id all')))

-- | The weights on the card learn from the play of board `i`, if it plays with them and the
-- | setting is on: one step of temporal-difference learning (`AI.learn`) from each placement's
-- | experience. (They are saved when the game ends, not after every step, to spare the storage.)
learnFrom :: App -> Int -> Experience -> Effect Unit
learnFrom app i e = do
  mine <- playsCard app i
  when mine $ Ref.modify_ (\m -> if m.learn then m { net = learn learnRate e m.net } else m) app.brain

-- | A finished game that a neural CPU played with the weights on the card counts for them; what
-- | they learned is kept.
rememberGame :: App -> Effect Unit
rememberGame app = do
  bs <- Ref.read app.boards
  mine <- for (filter (\b -> b.cpu == Just neuralLevel) bs) (playsCard app <<< _.idx)
  when (elem true mine) do
    m <- Ref.modify (\x -> if x.learn then x { games = x.games + 1 } else x) app.brain
    saveSlot m

-- ---- practice against itself ----

-- | Exploration (chance of a random placement) and step size while practising.
practiceExplore :: Number
practiceExplore = 0.05

practiceRate :: Number
practiceRate = 0.005

-- | Practice games of `players` CPUs that share the network.
practice :: App -> Int -> Int -> Effect Unit
practice app total players = run app
  { total
  , ask: \seed net -> Play { players, explore: practiceExplore, rate: practiceRate, seed, net }
  , take: \before msg -> for (readPlayed msg) \played -> do
      keep app (\m -> m { net = Net.addChange m.net before played.net, games = m.games + 1 })
      pure played.scores
  , note: \k points -> progress (T.practicing k total points)
  , onPage: Just players
  , done: T.practiceDone total
  }

-- ---- lessons from the teacher ----

-- | How hard each game of imitation teaches: passes over its boards and step size.
imitatePasses :: Int
imitatePasses = 8

imitateRate :: Number
imitateRate = 0.005

-- | How many of the latest boards (with the teacher's worth of each) are kept to teach from
-- | again; every `reuseEvery`th of them is, with each game.
keptSamples :: Int
keptSamples = 12000

reuseEvery :: Int
reuseEvery = 3

-- | How long the teachers play in each game of imitation (ms of game time).
teacherMs :: Number
teacherMs = 60000.0

-- | Learn from the chain-building teacher. It starts a new brain whose network adds nothing
-- | yet, so the rough sense decides at first.
imitate :: App -> Int -> Effect Unit
imitate app total = do
  id <- freshId
  learn <- learnSetting
  let fresh = newBrain id T.imitationWeights
  useNew app fresh { learn = learn, net = fresh.net { w2 = map (const 0.0) fresh.net.w2, b2 = 0.0 } }
  seen <- Ref.new []
  began <- D.nowMs
  progress (T.imitationStart total)
  run app
    { total
    , ask: \seed net -> Collect { seed, ms: teacherMs, net }
    , take: \_ msg -> for (readLessons msg) \boards -> do
        old <- Ref.read seen
        -- how far the network is from the teacher's worth of boards it has not learned from yet
        now <- Ref.read app.brain
        let gap = valueError now.net boards
        -- teach from the new boards and from some earlier ones, so the net does not swing with each game
        keep app (\m -> m { net = fitValues imitatePasses imitateRate (boards <> every reuseEvery old) m.net, games = m.games + 1 })
        Ref.write (takeEnd keptSamples (old <> boards)) seen
        pure [ length boards, gap, length old + length boards ]
    , note: \k counts -> do
        now <- D.nowMs
        let
          left = (now - began) / toNumber k * toNumber (total - k) / 1000.0
          at i = fromMaybe 0 (counts !! i)
        progress (T.imitating { done: k, total, boards: at 0, gap: toNumber (at 1) / 100.0, kept: at 2, left: ceil left })
    , onPage: Nothing
    , done: T.imitationDone total
    }

-- | Every n-th element, starting from the first.
every :: forall a. Int -> Array a -> Array a
every n xs = mapMaybe (\i -> xs !! i) (map (_ * n) (0 .. (length xs / n)))

-- ---- running the games of a job ----

-- | At most this many practice workers run at once (fewer when the machine has fewer processors).
maxWorkers :: Int
maxWorkers = 16

-- | What one run of practice does.
type Job =
  { total :: Int -- how many games
  , ask :: Int -> Net -> Request -- the request for one game, from a seed and the network now
  -- reads a worker's answer and learns from it, given the network the game began with; the
  -- numbers it gives are for `note` (Nothing: the answer cannot be read)
  , take :: Net -> String -> Effect (Maybe (Array Int))
  , note :: Int -> Array Int -> Effect Unit -- shows that the `k`th game is done
  , onPage :: Maybe Int -- how many CPUs the page plays with when no worker can (Nothing: it cannot)
  , done :: String -- the message at the end
  }

-- | A job that is running: the games sent to workers so far, the games finished, and what to
-- | do after each.
type Run = { app :: App, job :: Job, sent :: Ref Int, count :: Ref Int, onGame :: Ref (Effect Unit) }

-- | Do a job: keep awake, show the busy state, and start one worker per processor (never more
-- | than there are games), or carry on without them.
run :: App -> Job -> Effect Unit
run app job = do
  B.keepAwake
  Ref.modify_ (_ { training = true }) app.g
  renderBrain app
  cores <- W.cores
  ws <- for (1 .. max 1 (min job.total (min maxWorkers cores))) (const (W.spawn workerScript))
  sent <- Ref.new 0
  count <- Ref.new 0
  onGame <- Ref.new (pure unit)
  let r = { app, job, sent, count, onGame }
  case sequence ws of
    Just pool -> do
      Ref.write pool app.workers
      for_ pool (drive r)
      watchBest r
    Nothing -> do
      traverse_ (traverse_ W.terminate) ws
      withoutWorkers r T.needsWorker

-- | Keep one worker busy: send it a game, learn from the answer, send the next.
drive :: Run -> W.Worker -> Effect Unit
drive r w = do
  base <- Ref.new (Net.init 1 1 1) -- the network that its game began with
  let
    request = do
      n <- Ref.read r.sent
      when (n < r.job.total) do
        Ref.write (n + 1) r.sent
        m <- Ref.read r.app.brain
        Ref.write m.net base
        seed <- randomInt 1 seedMax
        W.post w (writeRequest (r.job.ask seed m.net))
  W.onMessage w \msg -> whileTraining r.app do
    before <- Ref.read base
    got <- r.job.take before msg
    case got of
      Nothing -> switchToPage r
      Just counts -> do
        k <- Ref.modify (_ + 1) r.count
        r.job.note k counts
        join (Ref.read r.onGame)
        if k >= r.job.total then endPractice r.app r.job.done else request
  W.onError w (switchToPage r)
  request

whileTraining :: App -> Effect Unit -> Effect Unit
whileTraining app act = Ref.read app.g >>= \g -> when g.training act

-- | The workers failed: stop them and carry on without.
switchToPage :: Run -> Effect Unit
switchToPage r = whileTraining r.app do
  stopWorkers r.app
  withoutWorkers r T.workerStopped

-- | Play the rest of the games on the page, or end with a message if the job cannot be done there.
withoutWorkers :: Run -> String -> Effect Unit
withoutWorkers r message = case r.job.onPage of
  Just players -> Ref.read r.count >>= \k -> onPage r players (k + 1)
  Nothing -> endPractice r.app message

-- | Stop every worker at once.
stopWorkers :: App -> Effect Unit
stopWorkers app = do
  Ref.read app.workers >>= traverse_ W.terminate
  Ref.write [] app.workers

-- | End practice, whether it ran its course or was stopped.
endPractice :: App -> String -> Effect Unit
endPractice app message = do
  B.letSleep
  Ref.modify_ (_ { training = false }) app.g
  stopWorkers app
  progress message
  renderBrain app

-- | Practice in a worker goes on during play; practice on the page would slow
-- | the game down, so it ends when a game starts.
pausePracticeForPlay :: App -> Effect Unit
pausePracticeForPlay app = do
  workers <- Ref.read app.workers
  whileTraining app (when (null workers) (endPractice app T.practiceInterrupted))

-- | Practice progress, on the setup screen and in the side panel.
progress :: String -> Effect Unit
progress s = D.setTextId Id.nnProgress s *> D.setTextId Id.nnLiveText s

-- ---- self-play on the page ----

-- | Practice on the page runs in slices of about this many milliseconds so the page stays
-- | alive; the clock is checked after every `ticksPerCheck` steps.
sliceMs :: Number
sliceMs = 50.0

ticksPerCheck :: Int
ticksPerCheck = 20

-- | Play the job's games from the `first`th on, one after another.
onPage :: Run -> Int -> Int -> Effect Unit
onPage { app, job } players first = game first
  where
  game k = do
    m <- Ref.read app.brain
    seed <- randomInt 1 seedMax
    play k (newSelfPlay m.net practiceExplore practiceRate players seed)
  play k sp = whileTraining app do
    t0 <- D.nowMs
    sp' <- slice t0 sp
    if finished sp' then do
      keep app (\m -> m { net = sp'.net, games = m.games + 1 })
      job.note k (scores sp')
      if k >= job.total then endPractice app job.done else D.after 0 (game (k + 1))
    else D.after 0 (play k sp')
  slice t0 sp
    | finished sp = pure sp
    | otherwise = do
        let sp' = ticks ticksPerCheck sp
        t <- D.nowMs
        if t - t0 > sliceMs then pure sp' else slice t0 sp'
  ticks :: Int -> SelfPlay -> SelfPlay
  ticks n sp = if n <= 0 || finished sp then sp else ticks (n - 1) (tick sp)

-- ---- keeping the best ----

-- | A trial of the network runs after every this many practice games.
trialEvery :: Int
trialEvery = 100

-- | Where the longest chain found while practising the brain `id`, and the slot holding
-- | the network that made it, are stored.
bestChainKey :: Int -> String
bestChainKey id = "jelly-bestchain-" <> show id

bestSlotKey :: Int -> String
bestSlotKey id = "jelly-bestslot-" <> show id

-- | One more worker tries the network every `trialEvery` games, and the network with the
-- | longest chain so far is kept in a slot of its own.
watchBest :: Run -> Effect Unit
watchBest { app, count, onGame } = W.spawn workerScript >>= traverse_ \w -> do
  cur <- Ref.read app.brain
  best <- D.storeGet (bestChainKey cur.id) "" >>= \s -> Ref.new (fromMaybe (-1.0) (Number.fromString s))
  busy <- Ref.new false
  last <- Ref.new (negate trialEvery)
  trying <- Ref.new cur
  let
    try = do
      k <- Ref.read count
      l <- Ref.read last
      idle <- not <$> Ref.read busy
      when (idle && k - l >= trialEvery) do
        Ref.write k last
        Ref.write true busy
        m <- Ref.read app.brain
        Ref.write m trying
        W.post w (writeRequest (Try m.net))
    better chain = do
      Ref.write chain best
      D.storeSet (bestChainKey cur.id) (show chain)
      kept <- D.storeGet (bestSlotKey cur.id) ""
      id <- maybe freshId pure (fromString kept)
      D.storeSet (bestSlotKey cur.id) (show id)
      now <- Ref.read app.brain
      tried <- Ref.read trying
      saveSlot { id, name: T.longestChainOf now.name, net: tried.net, games: tried.games, learn: false }
      renderBrain app
      offerWeights app
  W.onMessage w \msg -> do
    Ref.write false busy
    for_ (readTried msg) \t -> Ref.read best >>= \b -> when (t.chain > b) (better t.chain)
    whileTraining app try
  W.onError w (pure unit)
  Ref.modify_ (_ <> [ w ]) app.workers
  Ref.write try onGame
  try
