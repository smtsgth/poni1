-- | Self-play without a screen: two neural CPUs play a battle, as fast as the
-- | machine allows, and both learn from every step. Also a plain test of strength.
module Jelly.Train
  ( SelfPlay
  , newSelfPlay
  , newBattle
  , tick
  , finished
  , scores
  , winner
  , Trial
  , trial
  ) where

import Prelude

import Data.Array (all, filter, foldl, length, mapMaybe, mapWithIndex, snoc, updateAt, (!!))
import Data.Int (floor)
import Data.Maybe (Maybe(..), fromMaybe)
import Jelly.AI as AI
import Jelly.AI.Neural (learn)
import Jelly.Core (Board, Experience, Pair, randoms)
import Jelly.Logic (Env, Ev(..), newBoard, resetBoard, update)
import Jelly.Net (Net)

-- | Milliseconds of game time per step. Coarser than on screen, which makes training faster.
stepMs :: Number
stepMs = 50.0

-- | A battle is called off after this much game time.
limitMs :: Number
limitMs = 300000.0

pairsFrom :: Int -> Int -> Array Pair
pairsFrom seed n = map (\r -> { a: floor (r * 4.0) `mod` 4, b: floor (r * 4.0 * 7.0) `mod` 4 }) (randoms seed n)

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

-- | Two neural CPUs, ready to play; `explore` is how often they try an odd move
-- | and `rate` the size of each learning step.
newSelfPlay :: Net -> Number -> Number -> Int -> SelfPlay
newSelfPlay net explore rate = newBattle net explore rate false [ AI.neuralLevel, AI.neuralLevel ]

-- | A battle between CPUs of the given levels (the neural ones share the network).
-- | `deep` lets the neural ones look a pair ahead, as they do when playing for real.
newBattle :: Net -> Number -> Number -> Boolean -> Array Int -> Int -> SelfPlay
newBattle net explore rate deep levels seed = { boards, net, pairs, elapsed: 0.0, explore, deep, rate, memory: [], seen: 0 }
  where
  pairs = pairsFrom seed 3000
  env0 = { pairs, players: 2, elapsed: 0.0, brain: Just { net, explore, deep } }
  boards = mapWithIndex (\i lv -> (resetBoard env0 (newBoard i (Just lv) (seed + 977 * (i + 1)))).b) levels

finished :: SelfPlay -> Boolean
finished s = s.elapsed >= limitMs || not (all _.alive s.boards)

scores :: SelfPlay -> Array Int
scores s = map _.score s.boards

-- | Which board won: the one left standing, or the higher score when time ran out.
winner :: SelfPlay -> Int
winner s = case filter _.alive s.boards of
  [ w ] -> w.idx
  _ -> if (fromMaybe 0 (scores s !! 0)) >= (fromMaybe 0 (scores s !! 1)) then 0 else 1

-- | Advance both boards by one step, learning from what they report.
-- | (The first spawn happens in `newSelfPlay`, whose events are not needed.)
tick :: SelfPlay -> SelfPlay
tick s0 = (foldl one s0 [ 0, 1 ]) { elapsed = s0.elapsed + stepMs }
  where
  one s i = case s.boards !! i of
    Just b | b.alive ->
      let
        env = { pairs: s.pairs, players: 2, elapsed: s.elapsed, brain: Just { net: s.net, explore: s.explore, deep: s.deep } }
        st = update env stepMs b
        s1 = s { boards = replaceAt i st.b s.boards }
      in
        foldl react s1 st.evs
    _ -> s
    where
    react acc = case _ of
      EvLearn e -> remember e acc
      EvAttack n -> acc { boards = map (\o -> if o.idx /= i && o.alive then o { pending = o.pending + n } else o) acc.boards }
      _ -> acc
  replaceAt k v xs = map (\o -> if o.idx == k then v else o) xs

-- | Learn from a new step and from a few remembered ones.
remember :: Experience -> SelfPlay -> SelfPlay
remember e s = s { net = net, memory = memory, seen = s.seen + 1 }
  where
  old k = s.memory !! ((s.seen * 7 + k * 31) `mod` max 1 (length s.memory))
  replays = mapMaybe old [ 1, 2, 3 ]
  net = foldl (\n x -> learn s.rate x n) (learn s.rate e s.net) replays
  memory = if length s.memory < memoryMax then snoc s.memory e else fromMaybe s.memory (updateAt (s.seen `mod` memoryMax) e s.memory)

memoryMax :: Int
memoryMax = 600

-- | How a CPU does alone on a fixed run of pairs.
type Trial = { score :: Int, pieces :: Int, alive :: Boolean }

-- | Play one board alone until it loses or has placed `limit` pairs, and report.
-- | Nothing is learned. `level` 3 plays with the network.
trial :: Int -> Net -> Int -> Int -> Trial
trial level net seed limit = go (resetBoard env0 (newBoard 0 (Just level) seed)).b 0.0
  where
  pairs = pairsFrom seed (limit + 10)
  env t = { pairs, players: 1, elapsed: t, brain: Just { net, explore: 0.0, deep: true } } :: Env
  env0 = env 0.0
  go b t
    | not b.alive || b.qi > limit || t > 1.0e7 = { score: b.score, pieces: b.qi, alive: b.alive }
    | otherwise = go (update (env t) stepMs b).b (t + stepMs)
