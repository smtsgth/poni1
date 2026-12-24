-- | The same game rules as on screen (`Jelly.Logic.update`), run in fixed steps with no
-- | drawing: a `SelfPlay` holds the boards, the shared network, the pair queue and the time,
-- | and `tick` advances it. Events of each board are handled here instead of by `Jelly.Game`:
-- | a learning event teaches the network (`remember`), an attack sends garbage (`pickTarget`).
-- | This is what practice workers, the strength trials and the offline tests run.
-- |
-- | Self-play without a screen: two neural CPUs play a battle, as fast as the
-- | machine allows, and both learn from every step. Also a plain test of strength.
module Jelly.Train
  ( SelfPlay
  , newSelfPlay
  , newBattle
  , playGame
  , tick
  , finished
  , scores
  , winner
  , Trial
  , trial
  ) where

import Prelude

import Data.Array (filter, find, foldl, length, mapMaybe, mapWithIndex, replicate, snoc, updateAt, (!!), (..))
import Data.Int (floor)
import Data.Maybe (Maybe(..), fromMaybe)
import Jelly.AI.Neural (Brain, learn)
import Jelly.Config (alarmAt, fallMs, neuralLevel, noMinChain, popMs, thinkLight, thinkStrong)
import Jelly.Core (Board, Experience, Pair, pairFrom, randoms)
import Jelly.Logic (Env, Ev(..), newBoard, resetBoard, update)
import Jelly.Net (Net)

-- | Milliseconds of game time per step. Coarser than on screen, which makes training faster.
stepMs :: Number
stepMs = 50.0

-- | A battle is called off after this much game time.
limitMs :: Number
limitMs = 300000.0

-- | `n` pairs from a seed, the same for every board of a game (so a battle is fair).
pairsFrom :: Int -> Int -> Array Pair
pairsFrom seed n = map pairFrom (randoms seed n)

-- | How many pairs a battle has (far more than any battle uses), and how many spare ones
-- | a trial is given beyond its limit.
battlePairs :: Int
battlePairs = 3000

sparePairs :: Int
sparePairs = 10

-- | Keeps the random draws of the boards of a battle apart.
boardSeedStep :: Int
boardSeedStep = 977

-- | A trial is also cut off after this much game time.
trialLimitMs :: Number
trialLimitMs = 1.0e7

-- | How many remembered steps are learned again with each new one, and the pattern
-- | that picks them.
replays :: Int
replays = 3

replayStride :: Int
replayStride = 7

replayOffset :: Int
replayOffset = 31

-- | A battle between two boards that share one network.
type SelfPlay =
  { boards :: Array Board
  , net :: Net
  , pairs :: Array Pair
  , elapsed :: Number
  , explore :: Number
  , deep :: Boolean
  , rate :: Number
  , memory :: Array Experience -- recent steps, replayed to learn from each more than once
  , seen :: Int
  }

-- | `players` neural CPUs (2 to 4), ready to play; `explore` is how often they try an odd move
-- | and `rate` the size of each learning step.
newSelfPlay :: Net -> Number -> Number -> Int -> Int -> SelfPlay
newSelfPlay net explore rate players = newBattle net explore rate false (replicate players neuralLevel)

-- | The surroundings of a game nobody watches: the original timings, nothing drawn, no
-- | 連鎖縛り and the usual alarm (what is learned here is the same whatever is chosen for play).
headless :: Array Pair -> Int -> Number -> Brain -> Env
headless pairs players elapsed brain = { pairs, players, elapsed, brain: Just brain, quick: false, grid: false, pop: popMs, drop: fallMs, wait: 0.0, ask: false, minChain: noMinChain, alarm: alarmAt }

-- | A battle between CPUs of the given levels (the neural ones share the network).
-- | `deep` lets the neural ones look a pair ahead, as they do when playing for real.
newBattle :: Net -> Number -> Number -> Boolean -> Array Int -> Int -> SelfPlay
newBattle net explore rate deep levels seed = { boards, net, pairs, elapsed: 0.0, explore, deep, rate, memory: [], seen: 0 }
  where
  pairs = pairsFrom seed battlePairs
  env0 = headless pairs (length levels) 0.0 { net, explore, deep, think: if deep then thinkStrong else thinkLight }
  boards = mapWithIndex (\i lv -> (resetBoard env0 (newBoard i (Just lv) (seed + boardSeedStep * (i + 1)))).b) levels

-- | Play a whole self-play game and return how it ended.
playGame :: Net -> Number -> Number -> Int -> Int -> SelfPlay
playGame net explore rate players seed = go (newSelfPlay net explore rate players seed)
  where
  go s = if finished s then s else go (tick s)

finished :: SelfPlay -> Boolean
finished s = s.elapsed >= limitMs || length (filter _.alive s.boards) <= 1

scores :: SelfPlay -> Array Int
scores s = map _.score s.boards

-- | Which board won: the one left standing, or the higher score when time ran out.
winner :: SelfPlay -> Int
winner s = case filter _.alive s.boards of
  [ w ] -> w.idx
  _ -> fromMaybe 0 (map _.idx (foldl (\best b -> case best of
    Just w | w.score >= b.score -> best
    _ -> Just b) Nothing s.boards))

-- | Advance every board by one step, learning from what they report.
-- | (The first spawn happens in `newBattle`, whose events are not needed.)
tick :: SelfPlay -> SelfPlay
tick s0 = (foldl stepBoard s0 (0 .. (length s0.boards - 1))) { elapsed = s0.elapsed + stepMs }

-- | One step of board `i` (if it still lives): update it, store it, handle its events.
stepBoard :: SelfPlay -> Int -> SelfPlay
stepBoard s i = case s.boards !! i of
  Just b | b.alive ->
    let
      env = headless s.pairs (length s.boards) s.elapsed { net: s.net, explore: s.explore, deep: s.deep, think: if s.deep then thinkStrong else thinkLight }
      st = update env stepMs b
    in
      foldl (react i) (s { boards = map (\o -> if o.idx == i then st.b else o) s.boards }) st.evs
  _ -> s

-- | What an event from board `i` does: teaches the network or sends garbage.
react :: Int -> SelfPlay -> Ev -> SelfPlay
react i s = case _ of
  EvLearn e -> remember e s
  EvAttack n -> case pickTarget i s of
    Just t -> s { boards = map (\o -> if o.idx == t then o { pending = o.pending + n } else if o.idx == i then o { target = t } else o) s.boards }
    Nothing -> s
  _ -> s

-- | Keep hitting the same rival while a chain lasts, else take turns among them.
pickTarget :: Int -> SelfPlay -> Maybe Int
pickTarget i s = case kept of
  Just t | chain > 1 -> Just t.idx
  _ -> map _.idx (rivals !! (floor (s.elapsed / stepMs) `mod` max 1 (length rivals)))
  where
  me = s.boards !! i
  chain = fromMaybe 0 (map _.chain me)
  rivals = filter (\o -> o.idx /= i && o.alive) s.boards
  kept = find (\o -> Just o.idx == map _.target me) rivals

-- | Learn from a new step and from `replays` remembered ones (picked by a fixed pattern), then
-- | remember the new one (replacing the oldest once `memoryMax` are kept).
remember :: Experience -> SelfPlay -> SelfPlay
remember e s = s { net = net, memory = memory, seen = s.seen + 1 }
  where
  old k = s.memory !! ((s.seen * replayStride + k * replayOffset) `mod` max 1 (length s.memory))
  again = mapMaybe old (1 .. replays)
  net = foldl (\n x -> learn s.rate x n) (learn s.rate e s.net) again
  memory = if length s.memory < memoryMax then snoc s.memory e else fromMaybe s.memory (updateAt (s.seen `mod` memoryMax) e s.memory)

-- | How many recent steps are remembered for replay.
memoryMax :: Int
memoryMax = 600

-- | How a CPU does alone on a fixed run of pairs.
type Trial = { score :: Int, pieces :: Int, alive :: Boolean }

-- | Play one board alone until it loses or has placed `limit` pairs, and report.
-- | Nothing is learned. The neural level plays with the network.
trial :: Int -> Net -> Int -> Int -> Trial
trial level net seed limit = go (resetBoard env0 (newBoard 0 (Just level) seed)).b 0.0
  where
  pairs = pairsFrom seed (limit + sparePairs)
  env t = headless pairs 1 t { net, explore: 0.0, deep: true, think: thinkStrong }
  env0 = env 0.0
  go b t
    | not b.alive || b.qi > limit || t > trialLimitMs = { score: b.score, pieces: b.qi, alive: b.alive }
    | otherwise = go (update (env t) stepMs b).b (t + stepMs)
