-- | The neural CPU. A network rates the board each placement would leave; the
-- | CPU takes the placement with the best rating plus the points it earns at once.
-- | The ratings are learned from play: each choice is nudged towards what the
-- | next one turned out to be worth (temporal-difference learning).
module Jelly.AI.Neural
  ( Brain
  , Memory
  , brainOf
  , learnRate
  , newNet
  , plan
  , planOn
  , learn
  , rewardOf
  , deathReward
  ) where

import Prelude

import Data.Array (foldl, length, snoc, sortBy, take, (!!))
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Jelly.AI.Features (features, nFeatures, prior)
import Jelly.AI.Sim (IGrid, Result, at, moves, place, toI)
import Jelly.AI.Teacher (nextWeight, rateWith)
import Jelly.Core (AiPlan, Experience, Grid, Pair, Piece, nextRand)
import Jelly.Net (Net)
import Jelly.Net as Net

-- | What the neural CPU plays with: the network, how often it tries a random
-- | placement instead (0 for serious play), and whether it looks one pair ahead.
type Brain = { net :: Net, explore :: Number, deep :: Boolean, think :: Int }

-- | What the neural CPU has learned so far and whether play teaches it more.
type Memory = { id :: Int, name :: String, net :: Net, games :: Int, learn :: Boolean }

-- | The brain to play a game with: it tries odd moves now and then only while learning.
brainOf :: Int -> Memory -> Brain
brainOf think m = { net: m.net, explore: if m.learn then 0.03 else 0.0, deep: true, think }

-- | Size of each learning step.
learnRate :: Number
learnRate = 0.02

-- | How much the teacher's rating of a placement (see `Jelly.AI.Teacher`) counts, added
-- | to the network's own, when the CPU looks a pair ahead and is set to think hard.
teacherMix :: Number
teacherMix = 4.0

-- | How many of the best-looking placements are looked into when thinking ahead: the
-- | usual setting (1) takes 4 and adds the teacher's rating, the strong one (2) takes 6 and the strongest (3) all 22.
-- | The light setting (0) does not look ahead at all.
looks :: Int -> Int
looks think = if think >= 3 then 22 else if think >= 2 then 6 else 4

-- | How much the future counts for compared with points now.
discount :: Number
discount = 0.95

-- | Points scaled so that an ordinary clear is worth about 1.
rewardOf :: Int -> Number
rewardOf pts = min 6.0 (toNumber pts / 320.0)

-- | What running out of room is worth.
deathReward :: Number
deathReward = -3.0

hiddenUnits :: Int
hiddenUnits = 16

newNet :: Int -> Net
newNet seed = Net.init seed nFeatures hiddenUnits

-- | What a board is worth: the rough sense plus what the network has learned on top.
worth :: Net -> Array Number -> Number
worth net f = prior f + Net.forward net f

-- | What the best placement of pair `p` on grid `g` is worth to the network (as
-- | `bestAfter`) and to the teacher, both from one pass over the placements.
bestAfterBoth :: Net -> IGrid -> Pair -> { net :: Number, teacher :: Number }
bestAfterBoth net g p = foldl (\best m -> case place g m p.a p.b of
  Nothing -> best
  Just r ->
    let f = features r
    in { net: max best.net (outcome net r f), teacher: max best.teacher (rateWith f r) }) { net: -1.0e9, teacher: -1.0e6 } moves

-- | The value of ending up at `r`: points now plus the discounted worth of the board, or a loss.
outcome :: Net -> Result -> Array Number -> Number
outcome net r f
  | at r.g 2 1 >= 0 = deathReward
  | otherwise = rewardOf r.points + discount * worth net f

-- | Choose a placement for the pair `cur` (`nx` follows it). With `deep`, the few
-- | best-looking placements are also tried against every placement of `nx`.
plan :: Brain -> Grid -> Piece -> Pair -> Int -> AiPlan
plan brain grid = planOn brain (toI grid)

-- | The same on a grid of colours.
planOn :: Brain -> IGrid -> Piece -> Pair -> Int -> AiPlan
planOn brain g0 cur nx seed =
  let
    options = foldl (\acc m -> case place g0 m cur.a cur.b of
      Nothing -> acc
      Just r ->
        let f = features r
        in snoc acc { m, v: outcome brain.net r f, f, r }) [] moves
    -- the light setting does not look ahead at all
    ahead = brain.deep && brain.think > 0
    candidates = if ahead then take (looks brain.think) (sortBy (comparing (negate <<< _.v)) options) else options
    looked o
      | at o.r.g 2 1 >= 0 = o.v
      | otherwise =
          let after = bestAfterBoth brain.net o.r.g nx
          in rewardOf o.r.points + discount * (0.5 * worth brain.net o.f + 0.5 * after.net)
            + (if brain.think > 0 then teacherMix * (rateWith o.f o.r + nextWeight * after.teacher) else 0.0)
    scored = if ahead then map (\o -> o { v = looked o }) candidates else candidates
    -- worse than any real placement, so any option beats it
    none = { m: { x: cur.x, r: cur.r }, v: -1.0e9, f: [], r: { g: [], chain: 0, cleared: 0, points: 0, groups: [] } }
    best = foldl (\b o -> if o.v > b.v then o else b) none scored
    Tuple s1 roll = nextRand seed
    Tuple _ pick = nextRand s1
    chosen =
      if roll < brain.explore && length options > 0
        then fromMaybe best (options !! min (length options - 1) (floor (pick * toNumber (length options))))
        else best
  in
    if length options == 0 then { x: cur.x, r: cur.r, t: -150.0, tries: 6, feat: [] }
    else { x: chosen.m.x, r: chosen.m.r, t: -150.0, tries: 0, feat: chosen.f }

-- | Learn from one step of experience.
learn :: Number -> Experience -> Net -> Net
learn lr e net = Net.train lr net e.feat target
  where
  -- the network supplies only what the rough sense leaves out
  target = (case e.next of
    Just f -> e.reward + discount * worth net f
    Nothing -> e.reward) - prior e.feat
