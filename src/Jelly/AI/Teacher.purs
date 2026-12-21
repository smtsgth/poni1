-- | A hand-made CPU that aims for long chains, as a teacher for the neural one:
-- | it does not pop small groups early, keeps boards that one more jelly could set
-- | off into a chain, and pops at once when the stacks get dangerously tall.
module Jelly.AI.Teacher (plan, lookahead) where

import Prelude

import Data.Array (foldl, (!!))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Jelly.AI.Features (features, prior)
import Jelly.AI.Sim (IGrid, Result, at, moves, place, toI)
import Jelly.Core (AiPlan, Grid, Pair, Piece)

-- | What a placement is worth: the board it leaves, with early small pops held against it.
rate :: Result -> Number
rate r
  | at r.g 2 1 >= 0 = -1.0e6
  | otherwise =
      let
        f = features r
        f' i = fromMaybe 0.0 (f !! i)
        danger = f' 18 > 0.5 || f' 11 > 0.7
        points = toNumber r.points / 320.0
        popped
          | r.chain == 0 = 0.0
          | danger = points
          | r.chain >= longChain = points
          | otherwise = -0.6 * toNumber (longChain - r.chain)
      in
        prior f + seedWeight * f' 24 + waysWeight * f' 25 + popped

longChain :: Int
longChain = 6

seedWeight :: Number
seedWeight = 3.0

waysWeight :: Number
waysWeight = 1.0

-- | The best rating over every placement of a pair on a grid.
bestOf :: IGrid -> Pair -> Number
bestOf g p = foldl (\b m -> case place g m p.a p.b of
  Nothing -> b
  Just r -> max b (rate r)) (-1.0e6) moves

-- | The teacher's view of a placement `r` once the pair `nx` is known: the rating of
-- | the board it leaves plus, discounted, the best the next pair could do from there.
lookahead :: Result -> Pair -> Number
lookahead r nx = rate r + (if at r.g 2 1 >= 0 then 0.0 else 0.6 * bestOf r.g nx)

-- | Choose a placement: the rating of the board it leaves plus, discounted, the best
-- | the next pair could do from there.
plan :: Grid -> Piece -> Pair -> Int -> AiPlan
plan grid cur nx _ =
  let
    g0 = toI grid
    pick best m = case place g0 m cur.a cur.b of
      Nothing -> best
      Just r ->
        let v = rate r + (if at r.g 2 1 >= 0 then 0.0 else 0.6 * bestOf r.g nx)
        in case best of
          Just b | b.v >= v -> best
          _ -> Just { m, v, f: features r }
  in
    case foldl pick Nothing moves of
      Just b -> { x: b.m.x, r: b.m.r, t: -150.0, tries: 0, feat: [] }
      Nothing -> { x: cur.x, r: cur.r, t: -150.0, tries: 6, feat: [] }
