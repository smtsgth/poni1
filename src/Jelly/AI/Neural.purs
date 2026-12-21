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
import Jelly.AI.Teacher (lookahead)
import Jelly.Core (AiPlan, Experience, Grid, Pair, Piece, nextRand)
import Jelly.Net (Net)
import Jelly.Net as Net

-- | What the neural CPU plays with: the network, how often it tries a random
-- | placement instead (0 for serious play), and whether it looks one pair ahead.
type Brain = { net :: Net, explore :: Number, deep :: Boolean }

-- | What the neural CPU has learned so far and whether play teaches it more.
type Memory = { id :: Int, name :: String, net :: Net, games :: Int, learn :: Boolean }

-- | The brain to play a game with: it tries odd moves now and then only while learning.
brainOf :: Memory -> Brain
brainOf m = { net: m.net, explore: if m.learn then 0.03 else 0.0, deep: true }

-- | Size of each learning step.
learnRate :: Number
learnRate = 0.02

-- | How much the teacher's rating of a placement (see `Jelly.AI.Teacher`) counts, added
-- | to the network's own, when the CPU looks a pair ahead. 0 leaves it to the network.
teacherMix :: Number
teacherMix = 4.0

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

-- | The best a placement of pair `p` can lead to on grid `g`, counting points now and the worth of the board left.
bestAfter :: Net -> IGrid -> Pair -> Number
bestAfter net g p = foldl (\best m -> case place g m p.a p.b of
  Nothing -> best
  Just r -> max best (outcome net r (features r))) (-1.0e9) moves

-- | The value of ending up at `r`: points now plus the discounted worth of the board, or a loss.
outcome :: Net -> Result -> Array Number -> Number
outcome net r f
  | at r.g 2 1 >= 0 = deathReward
  | otherwise = rewardOf r.points + discount * worth net f

-- | Choose a placement for the pair `cur` (`nx` follows it). With `deep`, the few
-- | best-looking placements are also tried against every placement of `nx`.
plan :: Brain -> Grid -> Piece -> Pair -> Int -> AiPlan
plan brain grid cur nx seed =
  let
    g0 = toI grid
    options = foldl (\acc m -> case place g0 m cur.a cur.b of
      Nothing -> acc
      Just r ->
        let f = features r
        in snoc acc { m, v: outcome brain.net r f, f, r }) [] moves
    candidates = if brain.deep then take (if teacherMix > 0.0 then 6 else 4) (sortBy (comparing (negate <<< _.v)) options) else options
    looked o
      | at o.r.g 2 1 >= 0 = o.v
      | otherwise =
          rewardOf o.r.points + discount * (0.5 * worth brain.net o.f + 0.5 * bestAfter brain.net o.r.g nx)
            + (if teacherMix > 0.0 then teacherMix * lookahead o.r nx else 0.0)
    scored = if brain.deep then map (\o -> o { v = looked o }) candidates else candidates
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
