-- | What the neural CPU sees of a board: numbers describing it, and a rough sense
-- | of how good it is that the network only has to correct.
module Jelly.AI.Features (nFeatures, features, prior, tallestAt, spawnFullAt, seedChainAt, seedWaysAt) where

import Prelude

import Data.Array (filter, foldl, length, modifyAt, replicate, (!!), (..))
import Data.Foldable (maximum, sum)
import Data.Int (round, toNumber)
import Data.Maybe (fromMaybe)
import Jelly.AI.Sim (Result, at, heights, potential)
import Jelly.Config (nextTallFrom, nextTallPenalty, sideLinkWorth, spawnTallFrom, spawnTallPenalty, stackLinkWorth, tallFrom, tallPenalty)
import Jelly.Core (cols, firstRow, garb, nColors, rows, spawnX, visibleRows)

-- | How many numbers `features` gives. Layout (index: meaning), used by `prior` and
-- | `Jelly.AI.Teacher` by number:
-- |   0-5   height of each column      6-10  height difference of neighbouring columns
-- |   11    tallest column             12    total height          13  garbage count
-- |   14    same-colour pairs side by side   15  same-colour pairs one over the other
-- |   16/17 groups of two / of three   18    danger flag (spawn column nearly full)
-- |   19    the spawn column's height squared
-- |   20-23 jellies of each colour
-- |   24    the longest chain one more jelly could start   25  how many placements would chain
-- |   26    chain made by the placement that led here      27  jellies it cleared
nFeatures :: Int
nFeatures = cols + (cols - 1) + 3 + 2 + 2 + 2 + nColors + 2 + 2

-- | Where the numbers that are picked out by place sit (see the layout above).
tallestAt :: Int
tallestAt = cols + (cols - 1)

sidePairsAt :: Int
sidePairsAt = tallestAt + 3

stackPairsAt :: Int
stackPairsAt = sidePairsAt + 1

threesAt :: Int
threesAt = stackPairsAt + 2

spawnFullAt :: Int
spawnFullAt = threesAt + 1

seedChainAt :: Int
seedChainAt = spawnFullAt + 2 + nColors

seedWaysAt :: Int
seedWaysAt = seedChainAt + 1

-- ---- scales ----
-- What each count is divided by, so that features lie about 0 to 1. The network
-- learned with these, so changing them spoils trained weights.

-- | Heights and, as they happen to share it, counts of same-colour pairs.
heightScale :: Number
heightScale = toNumber visibleRows

totalScale :: Number
totalScale = toNumber (visibleRows * cols)

garbageScale :: Number
garbageScale = 20.0

twosScale :: Number
twosScale = 8.0

threesScale :: Number
threesScale = 6.0

colourScale :: Number
colourScale = 16.0

-- | Counts that stop mattering above these.
seedChainCap :: Int
seedChainCap = 8

seedWaysCap :: Int
seedWaysCap = 12

chainCap :: Int
chainCap = 6

clearedCap :: Int
clearedCap = 12

-- | From this height the spawn column counts as nearly full.
fullSpawnHeight :: Int
fullSpawnHeight = 9

-- | Numbers describing a board, each roughly between 0 and 1: column heights and
-- | how uneven they are, same-colour neighbours and small groups (the seeds of
-- | chains), garbage, danger near the spawn point, how many of each colour, and
-- | what one more jelly could set off (the longest chain it could make, and in how
-- | many cases it would make a chain of two or more), and the chain and the jellies
-- | cleared by the placement that led here.
features :: Result -> Array Number
features { g, groups, chain, cleared } =
  map (\n -> toNumber n / heightScale) hs
    <> map (\x -> toNumber (abs' (h x - h (x + 1))) / heightScale) (0 .. (cols - 2))
    <> [ toNumber (fromMaybe 0 (maximum hs)) / heightScale, toNumber (sum hs) / totalScale, toNumber garbage / garbageScale ]
    <> [ toNumber tally.horiz / heightScale, toNumber tally.vert / heightScale ]
    <> [ toNumber (sizes 2) / twosScale, toNumber (sizes 3) / threesScale ]
    <> [ if h spawnX >= fullSpawnHeight then 1.0 else 0.0, let d = toNumber (h spawnX) / heightScale in d * d ]
    <> map (\c -> toNumber (colour c) / colourScale) (0 .. (nColors - 1))
    <> [ toNumber (min seedChainCap pot.best) / toNumber seedChainCap, toNumber (min seedWaysCap pot.ways) / toNumber seedWaysCap ]
    <> [ toNumber (min chainCap chain) / toNumber chainCap, toNumber (min clearedCap cleared) / toNumber clearedCap ]
  where
  groupSizes = map length groups
  -- what one more jelly could set off
  pot = potential g groups
  hs = heights g
  h x = fromMaybe 0 (hs !! x)
  abs' v = if v < 0 then -v else v
  -- one pass over the visible rows
  tally = foldl add { colours: replicate nColors 0, garbage: 0, horiz: 0, vert: 0 } ((firstRow * cols) .. (rows * cols - 1))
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

-- | Costs each row of difference between neighbouring columns.
unevenPenalty :: Number
unevenPenalty = 2.0

-- | The sum of likes and dislikes is divided by this, and then kept within these bounds.
priorScale :: Number
priorScale = 300.0

priorMin :: Number
priorMin = -3.0

priorMax :: Number
priorMax = 2.0

-- | A rough sense of how good a board is, from the numbers in `features`: neighbours of
-- | the same colour are good, tall or uneven stacks (above all in the middle) are bad.
-- | The network learns what this gets wrong.
prior :: Array Number -> Number
prior f = clip (toNumber (links - tall - centre - spread) / priorScale)
  where
  at i = fromMaybe 0.0 (f !! i)
  -- back to counts of rows and pairs (groups of three come out doubled: see `threesScale`)
  raw i = at i * heightScale
  clip v = max priorMin (min priorMax v)
  links = round (raw sidePairsAt * toNumber sideLinkWorth + raw stackPairsAt * toNumber stackLinkWorth + raw threesAt * threeBonus)
  tall = round (sum (map (\i -> max 0.0 (raw i - toNumber tallFrom) * toNumber tallPenalty) (0 .. (cols - 1))))
  centre = round (max 0.0 (raw spawnX - toNumber spawnTallFrom) * toNumber spawnTallPenalty + max 0.0 (raw (spawnX + 1) - toNumber nextTallFrom) * toNumber nextTallPenalty)
  spread = round (sum (map (\i -> raw (cols + i) * unevenPenalty) (0 .. (cols - 2))))
