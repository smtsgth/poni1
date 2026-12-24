-- | ## How practice runs
-- |
-- | Two kinds of practice share one engine (`run`), described by a `Job`:
-- |   * self-play (`practice`): CPUs play each other and the network is trained by
-- |     temporal-difference learning as they go (`Jelly.Train`);
-- |   * imitation (`imitate`): two teachers play, and only their decisions are sent back.
-- |
-- | `run` starts one worker per processor (up to `maxWorkers`; `drive` keeps each busy):
-- | a worker is sent a request (`job.ask`: seed, settings, and the current network as
-- | base64), plays one game, and sends back a reply (`job.take` reads it). Where workers are
-- | not allowed (a page opened from a file), self-play falls back to playing on the page in
-- | slices of `sliceMs`, which `inline` schedules; imitation then stops with a message.
-- | `count` is the number of finished games, shared by all workers.
-- |
-- | Self-play changes are merged: each game started from the network as it was when sent
-- | (`base`); when it ends, only its change (after - before) is added to the current network
-- | (`Net.addChange`), so parallel games do not overwrite one another.
-- | Imitation could not be merged this way (it was unstable), so workers only collect the
-- | teacher's decisions and the page fits the network on them, one game at a time.
-- |
-- | `watchBest` runs one more worker that every `trialEvery` games plays trial games with
-- | the current network and keeps the one with the longest chain in a slot of its own.
-- |
-- | Practice runs in a worker where the
-- | browser allows one and on the page otherwise.
module Jelly.Practice (practice, imitate, endPractice, pausePracticeForPlay) where

import Prelude

import Data.Array (length, mapMaybe, null, takeEnd, (!!), (..))
import Data.Foldable (for_, traverse_)
import Data.Int (ceil, fromString, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Data.Traversable (sequence, traverse)
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import FFI.Browser as B
import FFI.Samples as Samples
import FFI.Worker as W
import Jelly.App (App)
import Jelly.Brain (freshId, keep, progress, renderBrain, useNew)
import Jelly.Brains (learnSetting, newBrain, saveSlot)
import Jelly.Config (seedMax)
import Jelly.Protocol (fieldSep, imitateTag, listSep, trialTag, workerScript)
import Jelly.Imitate (ValueSample, fitValues, valueError)
import Jelly.Dom as D
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Train (SelfPlay, finished, newSelfPlay, scores, tick)

-- | Practice on the page runs in slices of about this many milliseconds so the page stays alive.
sliceMs :: Number
sliceMs = 50.0

-- | At most this many practice workers run at once (fewer when the machine has fewer processors).
maxWorkers :: Int
maxWorkers = 16

-- | A trial of the network runs after every this many practice games.
trialEvery :: Int
trialEvery = 100

-- | Exploration (chance of a random placement) and step size while practising.
practiceExplore :: Number
practiceExplore = 0.05

practiceRate :: Number
practiceRate = 0.005

-- | Where the longest chain found while practising the brain `id`, and the slot holding
-- | the network that made it, are stored.
bestChainKey :: Int -> String
bestChainKey id = "jelly-bestchain-" <> show id

bestSlotKey :: Int -> String
bestSlotKey id = "jelly-bestslot-" <> show id

-- | On the page, the clock is checked after every this many steps of practice.
ticksPerCheck :: Int
ticksPerCheck = 20

-- | Of the earlier boards kept for imitation, every this many is learned from again.
reuseEvery :: Int
reuseEvery = 3

-- | Show one finished practice game.
-- | (`points` are the scores of the CPUs in that game.)
gameDone :: Int -> Int -> Array Int -> Effect Unit
gameDone k total points =
  progress ("自己対戦学習中… " <> show k <> "/" <> show total <> " 試合（直前の対戦 " <> joinWith " 対 " (map show points) <> "）")

-- | End practice, whether it ran its course or was stopped.
endPractice :: App -> String -> Effect Unit
endPractice app message = do
  B.letSleep
  Ref.modify_ (_ { training = false }) app.g
  stopWorkers app
  progress message
  renderBrain app

-- | Stop every worker at once.
stopWorkers :: App -> Effect Unit
stopWorkers app = do
  Ref.read app.workers >>= traverse_ W.terminate
  Ref.write [] app.workers

-- | Practice in a worker goes on during play; practice on the page would slow
-- | the game down, so it ends when a game starts.
pausePracticeForPlay :: App -> Effect Unit
pausePracticeForPlay app = do
  g <- Ref.read app.g
  workers <- Ref.read app.workers
  when (g.training && null workers) (endPractice app "ゲーム開始のため自己対戦学習を中断しました")

-- | Practice games against itself: in several workers at once where the browser
-- | allows them, so play carries on undisturbed, and otherwise on the page, a
-- | slice at a time. Each worker plays from the network as it was when its game
-- | began; its learning is added to the current network when the game ends.
practice :: App -> Int -> Int -> Effect Unit
practice app total players = run app total
  { ask: \seed net -> joinWith fieldSep [ show players, show practiceExplore, show practiceRate, show seed, net ]
  , take: \before head payload -> case Net.fromBase64 payload of
      Just net -> do
        keep app (\m -> m { net = Net.addChange m.net before net, games = m.games + 1 })
        pure (Just (mapMaybe fromString (split (Pattern listSep) head)))
      Nothing -> pure Nothing
  , note: gameDone
  , players: Just players
  }

-- | Learn from the chain-building teacher: each worker lets two teachers play for a
-- | while and teaches the network to rate the boards they chose highest. It starts
-- | a new brain whose network adds nothing yet, so the rough sense decides at first.
imitate :: App -> Int -> Effect Unit
imitate app total = do
  id <- freshId
  learn <- learnSetting
  let fresh = newBrain id "手本まね"
  useNew app fresh { learn = learn, net = fresh.net { w2 = map (const 0.0) fresh.net.w2, b2 = 0.0 } }
  seen <- Ref.new []
  began <- D.nowMs
  progress ("手本をまねて学習中… 0/" <> show total <> " 局（手本が遊んでいます。最初の1局がおわるまで約20秒かかります）")
  run app total
    { ask: \seed net -> joinWith fieldSep [ imitateTag, show seed, show teacherMs, net ]
    , take: \_ _ payload -> do
        let fresh' = Samples.decode payload :: Array ValueSample
        old <- Ref.read seen
        -- how far the network is from the teacher's worth of boards it has not learned from yet
        m0 <- Ref.read app.brain
        let gap = valueError m0.net fresh'
        -- teach from the new decisions and from some earlier ones, so the net does not swing with each game
        keep app (\m -> m { net = fitValues imitatePasses imitateRate (fresh' <> every reuseEvery old) m.net, games = m.games + 1 })
        Ref.write (takeEnd keptSamples (old <> fresh')) seen
        pure (Just [ length fresh', gap, length old + length fresh' ])
    , note: \k n counts -> do
        now <- D.nowMs
        let
          left = (now - began) / toNumber k * toNumber (n - k) / 1000.0
          at i = fromMaybe 0 (counts !! i)
        progress ("手本をまねて学習中… " <> show k <> "/" <> show n <> " 局（直前の局：集めた盤面 " <> show (at 0) <> "、手本の点数とのずれ " <> show (toNumber (at 1) / 100.0) <> "／ためた盤面 " <> show (at 2) <> "／残り約 " <> show (ceil' left) <> " 秒）")
    , players: Nothing
    }

-- | `ceil` under a name that does not clash with the one used in the arguments above.
ceil' :: Number -> Int
ceil' = ceil

-- | How hard each game of imitation teaches: passes over its decisions and step size.
imitatePasses :: Int
imitatePasses = 8

imitateRate :: Number
imitateRate = 0.005

-- | How many of the latest boards (with the teacher's worth of each) are kept to teach from again.
keptSamples :: Int
keptSamples = 12000

-- | Every n-th element, starting from the first.
every :: forall a. Int -> Array a -> Array a
every n xs = mapMaybe (\i -> xs !! i) (map (_ * n) (0 .. (length xs / n)))

-- | How long the teachers play in each game of imitation (ms of game time).
teacherMs :: Number
teacherMs = 60000.0

-- | What one run of practice does: the message for a worker, how a finished game is shown,
-- | and, for self-play, how many CPUs play (the page can play it when no worker can).
type Job = { ask :: Int -> String -> String, take :: Net -> String -> String -> Effect (Maybe (Array Int)), note :: Int -> Int -> Array Int -> Effect Unit, players :: Maybe Int }

-- | Run `total` games of a job: keep awake, show the busy state, start the workers (or
-- | fall back) and end with a message when all games are done or practice is stopped.
run :: App -> Int -> Job -> Effect Unit
run app total job = do
  B.keepAwake
  Ref.modify_ (_ { training = true }) app.g
  renderBrain app
  n <- poolSize
  ws <- traverse (const (W.spawn workerScript)) (1 .. n)
  case sequence ws of
    Just pool | not (null pool) -> inWorkers pool
    _ -> do
      traverse_ (traverse_ W.terminate) ws
      case job.players of
        Just ps -> inline ps 1
        Nothing -> endPractice app "手本をまねるには Worker が必要です（サーバー経由で開いてください）"
  where
  done = (if isJust job.players then "自己対戦学習おわり：" <> show total <> " 試合ぶん学習しました" else "手本まねおわり：" <> show total <> " 局ぶん学習しました")

  -- one worker per processor, and never more than there are games
  poolSize = do
    c <- W.cores
    pure (max 1 (min total (min maxWorkers c)))

  inWorkers pool = do
    count <- Ref.new 0
    sent <- Ref.new 0
    Ref.write pool app.workers
    onGame <- Ref.new (pure unit)
    for_ pool (drive count sent onGame)
    watchBest count onGame

  -- A separate worker tries the network every so often, and the network with the
  -- longest chain so far is kept in a slot of its own.
  watchBest count onGame = do
    mw <- W.spawn workerScript
    for_ mw \w -> do
      cur <- Ref.read app.brain
      let
        bestKey = bestChainKey cur.id
        slotKey = bestSlotKey cur.id
      best <- Ref.new (-1.0)
      saved <- D.storeGet bestKey ""
      for_ (Number.fromString saved) (\b -> Ref.write b best)
      busy <- Ref.new false
      last <- Ref.new (negate trialEvery)
      pending <- Ref.new { net: cur.net, games: cur.games }
      let
        try = do
          k <- Ref.read count
          l <- Ref.read last
          idle <- not <$> Ref.read busy
          when (idle && k - l >= trialEvery) do
            Ref.write k last
            Ref.write true busy
            m <- Ref.read app.brain
            Ref.write { net: m.net, games: m.games } pending
            W.post w (joinWith fieldSep [ trialTag, Net.toBase64 m.net ])
      W.onMessage w \msg -> do
        Ref.write false busy
        case split (Pattern fieldSep) msg of
          [ c, _ ] | Just chain <- Number.fromString c -> do
            b <- Ref.read best
            when (chain > b) do
              snap <- Ref.read pending
              Ref.write chain best
              D.storeSet bestKey (show chain)
              sid <- D.storeGet slotKey ""
              id' <- maybe freshId pure (fromString sid)
              D.storeSet slotKey (show id')
              m <- Ref.read app.brain
              saveSlot { id: id', name: m.name <> "・最長連鎖", net: snap.net, games: snap.games, learn: false }
              renderBrain app
          _ -> pure unit
        Ref.read app.g >>= \g -> when g.training try
      W.onError w (pure unit)
      Ref.modify_ (_ <> [ w ]) app.workers
      Ref.write try onGame
      try

  -- keep one worker busy: send it a game, learn from the reply, send the next
  drive count sent onGame w = do
    base <- Ref.new (Net.init 1 1 1)
    let
      request = do
        n <- Ref.read sent
        when (n < total) do
          Ref.write (n + 1) sent
          m <- Ref.read app.brain
          Ref.write m.net base
          seed <- randomInt 1 seedMax
          W.post w (job.ask seed (Net.toBase64 m.net))
      learned head payload = do
        before <- Ref.read base
        got <- job.take before head payload
        case got of
          Nothing -> switchToPage count
          Just counts -> do
            k <- Ref.modify (_ + 1) count
            job.note k total counts
            join (Ref.read onGame)
            if k >= total then endPractice app done else request
    W.onMessage w \msg -> do
      g <- Ref.read app.g
      when g.training case split (Pattern fieldSep) msg of
        [ head, payload ] -> learned head payload
        _ -> switchToPage count
    W.onError w (switchToPage count)
    request

  -- the worker is unavailable (or failed): carry on on the page
  switchToPage count = do
    g <- Ref.read app.g
    when g.training do
      k <- Ref.read count
      stopWorkers app
      case job.players of
        Just ps -> inline ps (k + 1)
        Nothing -> endPractice app "Worker が止まったので手本まねを終えました"

  inline players from = game from
    where
    game k = do
      m <- Ref.read app.brain
      seed <- randomInt 1 seedMax
      play k (newSelfPlay m.net practiceExplore practiceRate players seed)
    play k sp = do
      g <- Ref.read app.g
      when g.training do
        t0 <- D.nowMs
        sp' <- slice t0 sp
        if finished sp' then do
          keep app (\m -> m { net = sp'.net, games = m.games + 1 })
          job.note k total (scores sp')
          if k >= total then endPractice app done else D.after 0 (game (k + 1))
        else D.after 0 (play k sp')
    slice t0 sp
      | finished sp = pure sp
      | otherwise = do
          let sp' = ticks ticksPerCheck sp
          t <- D.nowMs
          if t - t0 > sliceMs then pure sp' else slice t0 sp'
    ticks :: Int -> SelfPlay -> SelfPlay
    ticks n sp = if n <= 0 || finished sp then sp else ticks (n - 1) (tick sp)
