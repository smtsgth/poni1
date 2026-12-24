-- | ## Overview
-- |
-- | How a decision is made, from the outside in:
-- |   1. `planOn` lists every placement of the falling pair (`moves` x `place` in `Jelly.AI.Sim`;
-- |      about 22 of them: a column and a rotation each).
-- |   2. Each placement leaves a board. `features` turns it into 28 numbers, and `worth` rates
-- |      them: `prior` (a hand-made sense of a good board) plus what the network learned on top.
-- |   3. `outcome` = points earned at once + discount * worth of the board; a placement that
-- |      blocks the spawn point is a loss (`deathReward`).
-- |   4. Thinking settings (`Brain.think`): 0 takes the best `outcome`; 1/2/3 also look at the
-- |      next pair for the best 4/6/22 placements (`looks`) and add the teacher's rating
-- |      (`Jelly.AI.Teacher`) scaled by `teacherMix`.
-- |   5. While learning, with chance `Brain.explore` a random placement is taken instead.
-- |
-- | Learning (`learn`) is temporal-difference: the network is nudged so that a board's
-- | worth matches the reward it led to plus the discounted worth of the board after it.
-- |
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
import Jelly.AI.Teacher as Teacher
import Jelly.Config (lostWorth, maxTries, noRating, ordinaryClearPoints, quickPauseMs, thinkBest, thinkLight, thinkStrong)
import Jelly.Core (AiPlan, Experience, Grid, Pair, Piece, nextRand, spawnX, spawnY)
import Jelly.Net (Net)
import Jelly.Net as Net

-- | What the neural CPU plays with: the network, how often it tries a random
-- | placement instead (0 for serious play), and whether it looks one pair ahead.
type Brain = { net :: Net, explore :: Number, deep :: Boolean, think :: Int }

-- | What the neural CPU has learned so far and whether play teaches it more.
type Memory = { id :: Int, name :: String, net :: Net, games :: Int, learn :: Boolean }

-- | The brain to play a game with: it tries odd moves now and then only while learning.
brainOf :: Int -> Memory -> Brain
brainOf think m = { net: m.net, explore: if m.learn then learningExplore else 0.0, deep: true, think }

-- | How often a CPU that is still learning tries a random placement.
learningExplore :: Number
learningExplore = 0.03

-- | Size of each learning step.
learnRate :: Number
learnRate = 0.02

-- | How much the teacher's rating of a placement (see `Jelly.AI.Teacher`) counts, added
-- | to the network's own, when the CPU looks a pair ahead and is set to think hard.
teacherMix :: Number
teacherMix = 4.0

-- | How many of the best-looking placements are looked into when thinking ahead: the
-- | usual setting takes `usualLooks` and adds the teacher's rating, the strong one
-- | `strongLooks` and the strongest all of them.
-- | The light setting does not look ahead at all.
looks :: Int -> Int
looks think = if think >= thinkBest then length moves else if think >= thinkStrong then strongLooks else usualLooks

usualLooks :: Int
usualLooks = 4

strongLooks :: Int
strongLooks = 6

-- | Looking ahead, a board's worth and the best board the next pair could make from it
-- | share the future between them.
boardShare :: Number
boardShare = 0.5

nextShare :: Number
nextShare = 0.5

-- | How much the future counts for compared with points now.
discount :: Number
discount = 0.95

-- | Points scaled so that an ordinary clear is worth about 1, up to `rewardMax`.
rewardOf :: Int -> Number
rewardOf pts = min rewardMax (toNumber pts / ordinaryClearPoints)

rewardMax :: Number
rewardMax = 6.0

-- | The points that draw the choice: under 連鎖縛り a chain too short to send garbage
-- | counts for nothing, so the CPU would rather build on.
gain :: Int -> Result -> Number
gain minChain r = if r.chain >= minChain then rewardOf r.points else 0.0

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
bestAfterBoth :: Int -> Net -> IGrid -> Pair -> { net :: Number, teacher :: Number }
bestAfterBoth minChain net g p = foldl (\best m -> case place g m p.a p.b of
  Nothing -> best
  Just r ->
    let f = features r
    in { net: max best.net (outcome minChain net r f), teacher: max best.teacher (rateWith f r) }) { net: noRating, teacher: lostWorth } moves

-- | The value of ending up at `r`: points now plus the discounted worth of the board, or a loss.
outcome :: Int -> Net -> Result -> Array Number -> Number
outcome minChain net r f
  | at r.g spawnX spawnY >= 0 = deathReward
  | otherwise = gain minChain r + discount * worth net f

-- | Choose a placement for the pair `cur` (`nx` follows it). With `deep`, the few
-- | best-looking placements are also tried against every placement of `nx`.
-- | `minChain` is the shortest chain that sends garbage (1 = no 連鎖縛り). The grid is
-- | given in the form used for thinking (`Jelly.AI.Sim.toI`).
plan :: Int -> Brain -> Grid -> Piece -> Pair -> Int -> AiPlan
plan minChain brain grid = planOn minChain brain (toI grid)

-- | The same on a grid of colours.
planOn :: Int -> Brain -> IGrid -> Piece -> Pair -> Int -> AiPlan
planOn minChain brain g0 cur nx seed
  -- the strongest setting plays the teacher's way (its own rating, two pairs deep) and
  -- leaves the network out; the features of what it chose are kept for learning
  | brain.deep && brain.think >= thinkBest =
      let
        p = Teacher.planOn g0 cur nx seed
        feat = case place g0 { x: p.x, r: p.r } cur.a cur.b of
          Just r -> features r
          Nothing -> []
      in p { feat = feat }
  | otherwise =
  let
    options = foldl (\acc m -> case place g0 m cur.a cur.b of
      Nothing -> acc
      Just r ->
        let f = features r
        in snoc acc { m, v: outcome minChain brain.net r f, f, r }) [] moves
    -- `ahead` is false for the light setting (and for learning games without `deep`):
    -- every placement is then judged by `outcome` alone.
    ahead = brain.deep && brain.think > thinkLight
    candidates = if ahead then take (looks brain.think) (sortBy (comparing (negate <<< _.v)) options) else options
    -- The score of a candidate once the next pair is taken into account: points now,
    -- plus the future as `boardShare` of this board's worth and `nextShare` of the best board
    -- the next pair could make from it; with thinking on, the teacher's view of the same two steps.
    looked o
      | at o.r.g spawnX spawnY >= 0 = o.v
      | otherwise =
          let after = bestAfterBoth minChain brain.net o.r.g nx
          in gain minChain o.r + discount * (boardShare * worth brain.net o.f + nextShare * after.net)
            + (if brain.think > thinkLight then teacherMix * (rateWith o.f o.r + nextWeight * after.teacher) else 0.0)
    scored = if ahead then map (\o -> o { v = looked o }) candidates else candidates
    -- worse than any real placement, so any option beats it
    none = { m: { x: cur.x, r: cur.r }, v: noRating, f: [], r: { g: [], chain: 0, cleared: 0, points: 0, groups: [] } }
    best = foldl (\b o -> if o.v > b.v then o else b) none scored
    -- two random numbers from the seed: whether to explore, and which placement to take
    Tuple s1 roll = nextRand seed
    Tuple _ pick = nextRand s1
    chosen =
      if roll < brain.explore && length options > 0
        then fromMaybe best (options !! min (length options - 1) (floor (pick * toNumber (length options))))
        else best
  in
    -- `maxTries` marks "no placement fits"; the caller then just drops the pair where it is
    if length options == 0 then { x: cur.x, r: cur.r, t: -quickPauseMs, tries: maxTries, feat: [] }
    else { x: chosen.m.x, r: chosen.m.r, t: -quickPauseMs, tries: 0, feat: chosen.f }

-- | Learn from one step of experience.
learn :: Number -> Experience -> Net -> Net
learn lr e net = Net.train lr net e.feat target
  where
  -- target = (reward + discounted worth of the next board) - prior: the network is trained
  -- only on what the rough sense `prior` leaves out, since `worth` adds the two together.
  -- A step with no next board (the game ended) has just the reward.
  target = (case e.next of
    Just f -> e.reward + discount * worth net f
    Nothing -> e.reward) - prior e.feat
