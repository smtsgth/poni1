-- | A hand-made CPU that aims for long chains, as a teacher for the neural one:
-- | it does not pop small groups early, keeps boards that one more jelly could set
-- | off into a chain, and pops at once when the stacks get dangerously tall.
module Jelly.AI.Teacher (plan, planOn, rateWith, nextWeight) where

import Prelude

import Data.Array (foldl, snoc, sortBy, (!!))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Jelly.AI.Features (features, prior)
import Jelly.AI.Sim (IGrid, Result, at, moves, place, toI)
import Jelly.Core (AiPlan, Grid, Pair, Piece)

-- | What a placement is worth: the board it leaves, with early small pops held against it.
rate :: Result -> Number
rate r = rateWith (features r) r

-- | The same, given the features of the board `r` leaves.
rateWith :: Array Number -> Result -> Number
rateWith f r
  | at r.g 2 1 >= 0 = -1.0e6
  | otherwise =
      let
        -- feature by number (see the layout in `Jelly.AI.Features`)
        f' i = fromMaybe 0.0 (f !! i)
        -- danger: the spawn column is nearly full (18) or some column is above 70% (11)
        danger = f' 18 > 0.5 || f' 11 > 0.7
        points = toNumber r.points / 320.0
        popped
          | r.chain == 0 = 0.0
          | danger = points
          | r.chain >= longChain = points
          | otherwise = -0.6 * toNumber (longChain - r.chain)
      in
        prior f + seedWeight * f' 24 + waysWeight * f' 25 + popped

-- | A pop counts as worth doing only from a chain of this many (or when in danger);
-- | smaller early pops are penalised by 0.6 per missing link, so the teacher waits and
-- | builds. 6 gave chains of about 6, 8 gives about 7 in 120-second games.
longChain :: Int
longChain = 8

-- | Reward (x feature 24) for a board where one more jelly could start a long chain.
seedWeight :: Number
seedWeight = 3.0

-- | Reward (x feature 25) for the number of ways such a chain could be started.
waysWeight :: Number
waysWeight = 1.0

-- | The best rating over every placement of a pair on a grid.
bestOf :: IGrid -> Pair -> Number
bestOf g p = foldl (\b m -> case place g m p.a p.b of
  Nothing -> b
  Just r -> max b (rate r)) (-1.0e6) moves

-- | How much the best the next pair could do counts, against the rating of the board itself.
nextWeight :: Number
nextWeight = 0.6

-- | How many of the best-rated placements are also looked into with the next pair
-- | (the rest are not worth the time).
beam :: Int
beam = 4

-- | Choose a placement: the rating of the board it leaves plus, discounted, the best
-- | the next pair could do from there.
plan :: Grid -> Piece -> Pair -> Int -> AiPlan
plan grid = planOn (toI grid)

-- | The same on a grid of colours.
planOn :: IGrid -> Piece -> Pair -> Int -> AiPlan
planOn g0 cur nx _ =
  let
    options = foldl (\acc m -> case place g0 m cur.a cur.b of
      Nothing -> acc
      Just r ->
        let
          f = features r
        in snoc acc { m, r, f, v0: rateWith f r }) [] moves
    -- the rating that the `beam`-th best placement has: worse ones are left out
    cut = fromMaybe (-1.0e6) (map _.v0 (sortBy (comparing (negate <<< _.v0)) options !! (beam - 1)))
    pick best o
      | o.v0 < cut = best
      | otherwise =
          let v = o.v0 + (if at o.r.g 2 1 >= 0 then 0.0 else nextWeight * bestOf o.r.g nx)
          in case best of
            Just b | b.v >= v -> best
            _ -> Just { m: o.m, v }
  in
    case foldl pick Nothing options of
      Just b -> { x: b.m.x, r: b.m.r, t: -150.0, tries: 0, feat: [] }
      Nothing -> { x: cur.x, r: cur.r, t: -150.0, tries: 6, feat: [] }
