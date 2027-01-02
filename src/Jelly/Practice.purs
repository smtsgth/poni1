-- | The neural CPU's weights in use, and how they are taught.
-- |
-- | `app.brain` holds the weights on the card, which a neural CPU plays with unless its seat has
-- | chosen others. The first part of this module changes them and saves them (`Jelly.Brains`);
-- | `Jelly.CpuCards` shows them. They learn in three ways (those chosen by a seat do not learn):
-- |
-- |   * from play, while that setting is on (`learnFrom`, `rememberGame`);
-- |   * by practice against themselves (`practice`): CPUs that share the network play each
-- |     other, and it is trained by temporal-difference learning as they go (`Jelly.Train`);
-- |   * from the teacher (`imitate`): the workers let two teachers play and send back what the
-- |     teacher thinks of the boards, and the page fits the network to that.
-- |
-- | Practice and imitation share one engine (`run`), described by a `Job`. It starts a worker for
-- | each game that is to run at once and keeps each busy (`drive`): a worker is sent a request
-- | with a seed and the network as it is now, plays one game and answers. Each game of self-play changes
-- | its own copy of the network, so only its change is added to the network in use
-- | (`Net.addChange`), and games played side by side do not undo one another. (Imitation was
-- | unstable that way, which is why the page does its fitting, one game at a time.) Where
-- | workers are not allowed (a page opened from a file), self-play is played on the page, in
-- | slices (`onPage`), and imitation stops with a message.
module Jelly.Practice
  -- the weights in use
  ( keep, useBrain, addBrain, learnFrom, rememberGame
  -- practice
  , progress, practice, imitate, endPractice, pausePracticeForPlay
  ) where

import Prelude

import Data.Array (elem, filter, length, mapMaybe, null, takeEnd, (!!), (..))
import Data.Foldable (findMap, for_, traverse_)
import Data.Int (ceil, fromString, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Number as Number
import Data.Traversable (for, sequence)
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import FFI.Browser as B
import FFI.Worker as W
import Jelly.AI (Memory, learn)
import Jelly.App (App, playsCard)
import Jelly.Brains (bestChainKey, bestSlotKey, learnSetting, newBrain, nextId, openBrain, saveSlot, setCurrent)
import Jelly.Config (imitatePasses, imitateRate, keptSamples, learnRate, neuralLevel, practiceExplore, practiceRate, reuseEvery, seedMax, sliceMs, teacherMs, ticksPerCheck, trialEvery)
import Jelly.Core (Experience)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Protocol (Request(..), readLessons, readPlayed, readTried, workerScript, writeRequest)
import Jelly.Text as T
import Jelly.Train (Rival(..), SelfPlay, finished, fitValues, newSelfPlay, scores, taught, tick, valueError)

-- ---- the weights in use ----

-- | Change the weights in use and save them.
keep :: App -> (Memory -> Memory) -> Effect Unit
keep app f = do
  m <- Ref.modify f app.brain
  void (saveSlot m)

-- | Switch to a saved brain.
useBrain :: App -> Int -> Effect Unit
useBrain app id = do
  loaded <- openBrain id
  for_ loaded (putOnCard app)

-- | Make a brain the one in use.
putOnCard :: App -> Memory -> Effect Unit
putOnCard app m = do
  setCurrent m.id
  Ref.write m app.brain

-- | Save a new brain, made for the number it is given, and switch to it if it is saved. It learns
-- | from play if that setting is on. Gives whether it was saved.
addBrain :: App -> (Int -> Memory) -> Effect Boolean
addBrain app make = do
  id <- nextId
  learn <- learnSetting
  let m = (make id) { learn = learn }
  saved <- saveSlot m
  when saved (putOnCard app m)
  pure saved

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
    void (saveSlot m)

-- ---- practice against itself ----

-- | Practice: `total` games, `atOnce` of them side by side, the learner against the rivals
-- | that `rivals` gives for each game, counted from 0.
practice :: App -> { total :: Int, atOnce :: Int, rivals :: Int -> Effect (Array Rival) } -> Effect Unit
practice app { total, atOnce, rivals } = run app
  { total
  , atOnce
  , ask: \k seed net -> rivals k <#> \them ->
      Play { rivals: them, explore: practiceExplore, rate: practiceRate, seed, net }
  -- many games start from the same weights, so what a game changed is added to the weights as they
  -- are by now, rather than put in their place
  , take: \asked msg -> for (readPlayed msg) \played -> do
      case asked of
        Play q -> do
          keep app (\m -> m { net = Net.addChange m.net q.net played.net, games = m.games + 1 })
          keepOthers q.rivals played.others
        _ -> pure unit
      pure played.scores
  , note: \k points -> progress (T.practicing k total points)
  , onPage: Just rivals
  , done: T.practiceDone total
  }

-- | Save what rivals' weights learned in a game, added to them as they are stored by now.
keepOthers :: Array Rival -> Array { id :: Int, net :: Net } -> Effect Unit
keepOthers rivals others = for_ others \o ->
  for_ (findMap (before o.id) rivals) \from ->
    openBrain o.id >>= traverse_ \m -> void (saveSlot m { net = Net.addChange m.net from o.net, games = m.games + 1 })
  where
  before id = case _ of
    Weighted w | w.id == id -> Just w.net
    _ -> Nothing

-- ---- lessons from the teacher ----

-- | Learn from the chain-building teacher. It starts a new brain whose network adds nothing
-- | yet, so the rough sense decides at first; the teaching goes on only if that brain is saved.
imitate :: App -> { total :: Int, atOnce :: Int } -> Effect Unit
imitate app job = do
  saved <- addBrain app \id ->
    let fresh = newBrain id T.imitationWeights
    in fresh { net = fresh.net { w2 = map (const 0.0) fresh.net.w2, b2 = 0.0 } }
  when saved (teachFrom app job)

-- | Teach the brain in use from the teacher, in games of the job.
teachFrom :: App -> { total :: Int, atOnce :: Int } -> Effect Unit
teachFrom app { total, atOnce } = do
  -- the boards that have been judged so far, some of which are learned from again
  seen <- Ref.new []
  began <- D.nowMs
  progress (T.imitationStart total)
  run app
    { total
    , atOnce
    , ask: \_ seed net -> pure (Collect { seed, ms: teacherMs, net })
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

-- | What one run of practice does.
type Job =
  { total :: Int -- how many games
  , atOnce :: Int -- how many of them side by side
  , ask :: Int -> Int -> Net -> Effect Request -- the request for a game, from its number, a seed and the network now
  -- reads a worker's answer and learns from it, given what the worker was asked; the
  -- numbers it gives are for `note` (Nothing: the answer cannot be read)
  , take :: Request -> String -> Effect (Maybe (Array Int))
  , note :: Int -> Array Int -> Effect Unit -- shows that the `k`th game is done
  , onPage :: Maybe (Int -> Effect (Array Rival)) -- the rivals when the page plays itself, as no worker can (Nothing: it cannot)
  , done :: String -- the message at the end
  }

-- | A job that is running: the games sent to workers so far, the games finished, and what to
-- | do after each.
type Run = { app :: App, job :: Job, sent :: Ref Int, count :: Ref Int, onGame :: Ref (Effect Unit) }

-- | Do a job: keep awake and start a worker for each game that is to
-- | run at once (never more than there are games), or carry on without them.
run :: App -> Job -> Effect Unit
run app job = do
  B.keepAwake
  Ref.modify_ (_ { training = true }) app.g
  -- as many workers as games side by side, but no more than there are games
  ws <- for (1 .. max 1 (min job.total job.atOnce)) (const (W.spawn workerScript))
  sent <- Ref.new 0
  count <- Ref.new 0
  onGame <- Ref.new (pure unit)
  let r = { app, job, sent, count, onGame }
  -- only if all of them could be started
  case sequence ws of
    Just pool -> do
      Ref.write pool app.workers
      for_ pool (drive r)
      watchBest r
    Nothing -> do
      -- those that did start are of no use then
      traverse_ (traverse_ W.terminate) ws
      withoutWorkers r T.needsWorker

-- | Keep one worker busy: send it a game, learn from the answer, send the next.
drive :: Run -> W.Worker -> Effect Unit
drive r w = do
  base <- Ref.new (Try (Net.init 1 1 1)) -- what it was asked last
  let
    request = do
      -- (the workers share one count: whoever is free takes the next game)
      n <- Ref.read r.sent
      when (n < r.job.total) do
        Ref.write (n + 1) r.sent
        m <- Ref.read r.app.brain
        seed <- randomInt 1 seedMax
        asked <- r.job.ask n seed m.net
        -- what the worker learns is added later to the networks as they are by then, so remember
        -- which ones it began with
        Ref.write asked base
        W.post w (writeRequest asked)
  W.onMessage w \msg -> whileTraining r.app do
    -- an answer: `take` learns from it, or finds that it cannot be read
    before <- Ref.read base
    got <- r.job.take before msg
    case got of
      Nothing -> switchToPage r
      Just counts -> do
        -- one game more is done: say so, let the trial worker look, and go on or stop
        k <- Ref.modify (_ + 1) r.count
        r.job.note k counts
        join (Ref.read r.onGame)
        if k >= r.job.total then endPractice r.app r.job.done else request
  W.onError w (switchToPage r)
  request

-- | Only while practice runs: an answer may still come from a worker after it was stopped.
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
  Just rivals -> Ref.read r.count >>= \k -> onPage r rivals (k + 1)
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

-- | Play the job's games from the `first`th on, one after another.
onPage :: Run -> (Int -> Effect (Array Rival)) -> Int -> Effect Unit
onPage { app, job } rivals first = game first
  where
  -- each game starts from the brain as the one before left it
  game k = do
    m <- Ref.read app.brain
    seed <- randomInt 1 seedMax
    them <- rivals (k - 1)
    play k them (newSelfPlay m.net practiceExplore practiceRate them seed)
  -- one slice at a time, with the page getting its turn in between; the game goes on where the
  -- slice left it
  play k them sp = whileTraining app do
    t0 <- D.nowMs
    sp' <- slice t0 sp
    if finished sp' then do
      keep app (\m -> m { net = sp'.net, games = m.games + 1 })
      keepOthers them (taught sp')
      job.note k (scores sp')
      if k >= job.total then endPractice app job.done else D.after 0 (game (k + 1))
    else D.after 0 (play k them sp')
  slice t0 sp
    | finished sp = pure sp
    -- (the clock is not looked at after every step, as that would take longer than the step)
    | otherwise = do
        let sp' = ticks ticksPerCheck sp
        t <- D.nowMs
        if t - t0 > sliceMs then pure sp' else slice t0 sp'
  ticks :: Int -> SelfPlay -> SelfPlay
  ticks n sp = if n <= 0 || finished sp then sp else ticks (n - 1) (tick sp)

-- ---- keeping the best ----

-- | One more worker tries the network every `trialEvery` games, and the network with the
-- | longest chain so far is kept in a slot of its own. The longest chain and the slot are recorded
-- | only once that network is saved.
watchBest :: Run -> Effect Unit
watchBest { app, count, onGame } = W.spawn workerScript >>= traverse_ \w -> do
  cur <- Ref.read app.brain
  -- the longest chain any earlier practice of these weights reached
  best <- D.storeGet (bestChainKey cur.id) "" >>= \s -> Ref.new (fromMaybe (-1.0) (Number.fromString s))
  -- the count of games at the last trial, set so that the first one comes at once
  last <- Ref.new (negate trialEvery)
  -- what the worker is trying now, if anything
  trying <- Ref.new Nothing
  let
    try = do
      -- `try` is called after every game; it only acts when the worker is idle and enough
      -- games have been played since the last trial
      k <- Ref.read count
      l <- Ref.read last
      idle <- isNothing <$> Ref.read trying
      when (idle && k - l >= trialEvery) do
        Ref.write k last
        m <- Ref.read app.brain
        Ref.write (Just m) trying
        W.post w (writeRequest (Try m.net))
    -- a new best: it goes to the slot kept for the best, made the first time
    better tried chain = do
      -- the slot it had before is written over
      kept <- D.storeGet (bestSlotKey cur.id) ""
      id <- maybe nextId pure (fromString kept)
      now <- Ref.read app.brain
      saved <- saveSlot { id, name: T.longestChainOf now.name, net: tried.net, games: tried.games, learn: false }
      -- the pointers are set only once it is saved
      when saved do
        Ref.write chain best
        D.storeSet (bestChainKey cur.id) (show chain)
        D.storeSet (bestSlotKey cur.id) (show id)
  W.onMessage w \msg -> do
    answered <- Ref.read trying
    Ref.write Nothing trying
    for_ answered \tried -> for_ (readTried msg) \t -> Ref.read best >>= \b ->
      when (t.chain > b) (better tried t.chain)
    whileTraining app try
  W.onError w (pure unit)
  Ref.modify_ (_ <> [ w ]) app.workers
  -- from now on every finished game calls `try`; the first trial starts now
  Ref.write try onGame
  try
