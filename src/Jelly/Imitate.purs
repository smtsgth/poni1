-- | ## How the imitation works
-- |
-- |   * `collect`: two teachers play; at every new pair, the features of the board each
-- |     placement would leave are noted, along with which placement the teacher took.
-- |     That is one `Sample` (the teacher's choice is the "right answer").
-- |   * `lesson`/`fit`: the network's rating (`prior` + network) of the options is turned
-- |     into probabilities (softmax); the gradient pushes the chosen one up and the others
-- |     down. It works on the network's own output, so it keeps the hand-made `prior`.
-- |   * `agreement`: how often the network, picking the best-rated option, would match the
-- |     teacher. Shown while learning.
-- |
-- | Learning from a teacher: the chain-building hand-made CPU plays, and the network
-- | is taught to rate the board the teacher chose above the boards it passed over.
module Jelly.Imitate (Sample, collect, fit, lesson, agreement) where

import Prelude

import Data.Array (filter, foldl, length, mapWithIndex, snoc, (!!), (..))
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Int (round, toNumber)
import Data.Number (exp)
import Jelly.AI (teacherLevel)
import Jelly.AI.Features (features, prior)
import Jelly.AI.Sim (moves, place, toI)
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Train (finished, newBattle, tick)

-- | One decision of the teacher: the features of the board each placement would
-- | leave, and which of them it took.
type Sample = { options :: Array (Array Number), pick :: Int }

-- | How sharply the ratings are compared: the larger, the more a wrong order is punished.
sharpness :: Number
sharpness = 4.0

-- | Let two teachers play for `ms` of game time (or until one loses) and note each
-- | decision they make.
collect :: Int -> Number -> Array Sample
collect seed ms = go (newBattle (Net.init 1 1 1) 0.0 0.0 false [ teacherLevel, teacherLevel ] seed) [ 0, 0 ] []
  where
  -- `seen` holds, per board, the last pair counter handled, so each pair is noted once
  -- (the teacher's plan is ready from the pair's first frame on, `tries == 0`).
  go s seen out
    | finished s || s.elapsed >= ms = out
    | otherwise =
        let
          s' = tick s
          step acc b = case b.ai, b.cur of
            Just a, Just c | b.qi /= fromMaybe 0 (seen !! b.idx) && a.tries == 0 ->
              let
                g0 = toI b.grid
                legal = foldl (\xs m -> case place g0 m c.a c.b of
                  Just res -> snoc xs { m, f: features res }
                  Nothing -> xs) [] moves
                pick = foldl (\acc' (Tuple' k o) -> if o.m.x == a.x && o.m.r == a.r then k else acc') 0 (mapWithIndex Tuple' legal)
              in
                { seen: setAt b.idx b.qi acc.seen, out: if length legal > 1 then snoc acc.out { options: map _.f legal, pick } else acc.out }
            _, _ -> acc
          acc2 = foldl step { seen, out } s'.boards
        in
          go s' acc2.seen acc2.out
  setAt i v xs = mapWithIndex (\k x -> if k == i then v else x) xs

data Tuple' a b = Tuple' a b

-- | One teaching step on a decision: raise the rating of the chosen board and lower
-- | the others, in proportion to how wrong the current ratings are (softmax).
lesson :: Number -> Net -> Sample -> Net
lesson lr net smp = Net.descend lr net (mapWithIndex bump smp.options)
  where
  scores n = map (\f -> prior f + Net.forward n f) smp.options
  weights =
    let
      ss = map (_ * sharpness) (scores net)
      top = foldl max (-1.0e9) ss
      es = map (\v -> exp (v - top)) ss
      total = sum es
    in map (_ / total) es
  bump i f =
    let
      p = fromMaybe 0.0 (weights !! i)
      y = if i == smp.pick then 1.0 else 0.0
    in Net.gradient net f (sharpness * (p - y))

-- | Teach from every decision, `passes` times over.
fit :: Int -> Number -> Array Sample -> Net -> Net
fit passes lr samples net = foldl (\n _ -> foldl (lesson lr) n samples) net (1 .. passes)

-- | How often (in percent) the network, rating each placement as it does now, would
-- | have taken the placement the teacher took.
agreement :: Net -> Array Sample -> Int
agreement net samples
  | length samples == 0 = 0
  | otherwise = round (100.0 * toNumber (length (filter matches samples)) / toNumber (length samples))
  where
  matches smp = best smp == smp.pick
  best smp = _.k (foldl (\top (Tuple' k f) -> let v = prior f + Net.forward net f in if v > top.v then { k, v } else top) { k: 0, v: -1.0e9 } (mapWithIndex Tuple' smp.options))
