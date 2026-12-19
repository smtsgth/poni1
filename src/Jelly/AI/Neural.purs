-- | The neural CPU. A network rates the board each placement would leave; the
-- | CPU takes the placement with the best rating plus the points it earns at once.
-- | The ratings are learned from play: each choice is nudged towards what the
-- | next one turned out to be worth (temporal-difference learning).
module Jelly.AI.Neural
  ( Brain
  , Memory
  , brainOf
  , learnRate
  , nFeatures
  , newNet
  , features
  , plan
  , learn
  , rewardOf
  , deathReward
  ) where

import Prelude

import Data.Array (filter, foldl, length, modifyAt, snoc, sortBy, take, (!!), (..))
import Data.Foldable (maximum, sum)
import Data.Int (floor, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Jelly.AI.Sim (IGrid, Result, at, heights, moves, place, toI, potential)
import Jelly.Core (AiPlan, Experience, Grid, Pair, Piece, cols, garb, nColors, nextRand, rows)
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

nFeatures :: Int
nFeatures = 6 + 5 + 3 + 2 + 2 + 2 + nColors + 2

newNet :: Int -> Net
newNet seed = Net.init seed nFeatures hiddenUnits

-- | Numbers describing a board, each roughly between 0 and 1: column heights and
-- | how uneven they are, same-colour neighbours and small groups (the seeds of
-- | chains), garbage, danger near the spawn point, how many of each colour, and
-- | what one more jelly could set off (the longest chain it could make, and in how
-- | many cases it would make a chain of two or more).
features :: IGrid -> Array (Array Int) -> Array Number
features g groups =
  map (\n -> toNumber n / 12.0) hs
    <> map (\x -> toNumber (abs' (h x - h (x + 1))) / 12.0) (0 .. (cols - 2))
    <> [ toNumber (fromMaybe 0 (maximum hs)) / 12.0, toNumber (sum hs) / 72.0, toNumber garbage / 20.0 ]
    <> [ toNumber tally.horiz / 12.0, toNumber tally.vert / 12.0 ]
    <> [ toNumber (sizes 2) / 8.0, toNumber (sizes 3) / 6.0 ]
    <> [ if h 2 >= 9 then 1.0 else 0.0, let d = toNumber (h 2) / 12.0 in d * d ]
    <> map (\c -> toNumber (colour c) / 16.0) (0 .. (nColors - 1))
    <> [ toNumber (min 8 pot.best) / 8.0, toNumber (min 12 pot.ways) / 12.0 ]
  where
  groupSizes = map length groups
  -- what one more jelly could set off
  pot = potential g groups
  hs = heights g
  h x = fromMaybe 0 (hs !! x)
  abs' v = if v < 0 then -v else v
  -- one pass over the visible rows
  tally = foldl add { colours: [ 0, 0, 0, 0 ], garbage: 0, horiz: 0, vert: 0 } (cols .. (rows * cols - 1))
  add t i =
    let
      x = i `mod` cols
      y = i / cols
      c = at g x y
      live = c >= 0 && c < garb
    in
      if c < 0 then t
      else
        { colours: if live then fromMaybe t.colours (modifyAt c (_ + 1) t.colours) else t.colours
        , garbage: if c == garb then t.garbage + 1 else t.garbage
        , horiz: if live && x + 1 < cols && at g (x + 1) y == c then t.horiz + 1 else t.horiz
        , vert: if live && y + 1 < rows && at g x (y + 1) == c then t.vert + 1 else t.vert
        }
  colour c = fromMaybe 0 (tally.colours !! c)
  garbage = tally.garbage
  sizes n = length (filter (_ == n) groupSizes)

-- | How much the rough sense likes each group of three: the seeds of chains. Boards
-- | that keep several of them, rather than popping each at once, set up long chains
-- | (practice games reached 3 to 4 chains at best instead of 2 to 3).
threeBonus :: Number
threeBonus = 400.0

-- | A rough sense of how good a board is, from the numbers in `features`: neighbours of
-- | the same colour are good, tall or uneven stacks (above all in the middle) are bad.
-- | The network learns what this gets wrong.
prior :: Array Number -> Number
prior f = clip (toNumber (links - tall - centre - spread) / 300.0)
  where
  at i = fromMaybe 0.0 (f !! i)
  raw i = at i * 12.0
  clip v = max (-3.0) (min 2.0 v)
  links = round (raw 14 * 10.0 + raw 15 * 12.0 + raw 17 * threeBonus)
  tall = round (sum (map (\i -> max 0.0 (raw i - 7.0) * 25.0) (0 .. (cols - 1))))
  centre = round (max 0.0 (raw 2 - 6.0) * 60.0 + max 0.0 (raw 3 - 8.0) * 30.0)
  spread = round (sum (map (\i -> raw (cols + i) * 2.0) (0 .. (cols - 2))))

-- | What a board is worth: the rough sense plus what the network has learned on top.
worth :: Net -> Array Number -> Number
worth net f = prior f + Net.forward net f

-- | The best a placement of pair `p` can lead to on grid `g`, counting points now and the worth of the board left.
bestAfter :: Net -> IGrid -> Pair -> Number
bestAfter net g p = foldl (\best m -> case place g m p.a p.b of
  Nothing -> best
  Just r -> max best (outcome net r (features r.g r.groups))) (-1.0e9) moves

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
        let f = features r.g r.groups
        in snoc acc { m, v: outcome brain.net r f, f, r }) [] moves
    candidates = if brain.deep then take 4 (sortBy (comparing (negate <<< _.v)) options) else options
    looked o
      | at o.r.g 2 1 >= 0 = o.v
      | otherwise =
          rewardOf o.r.points + discount * (0.5 * worth brain.net o.f + 0.5 * bestAfter brain.net o.r.g nx)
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
