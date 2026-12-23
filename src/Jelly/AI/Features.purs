-- | What the neural CPU sees of a board: numbers describing it, and a rough sense
-- | of how good it is that the network only has to correct.
module Jelly.AI.Features (nFeatures, features, prior) where

import Prelude

import Data.Array (filter, foldl, length, modifyAt, (!!), (..))
import Data.Foldable (maximum, sum)
import Data.Int (round, toNumber)
import Data.Maybe (fromMaybe)
import Jelly.AI.Sim (Result, at, heights, potential)
import Jelly.Core (cols, garb, nColors, rows)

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
nFeatures = 6 + 5 + 3 + 2 + 2 + 2 + nColors + 2 + 2

-- | Numbers describing a board, each roughly between 0 and 1: column heights and
-- | how uneven they are, same-colour neighbours and small groups (the seeds of
-- | chains), garbage, danger near the spawn point, how many of each colour, and
-- | what one more jelly could set off (the longest chain it could make, and in how
-- | many cases it would make a chain of two or more), and the chain and the jellies
-- | cleared by the placement that led here.
features :: Result -> Array Number
features { g, groups, chain, cleared } =
  map (\n -> toNumber n / 12.0) hs
    <> map (\x -> toNumber (abs' (h x - h (x + 1))) / 12.0) (0 .. (cols - 2))
    <> [ toNumber (fromMaybe 0 (maximum hs)) / 12.0, toNumber (sum hs) / 72.0, toNumber garbage / 20.0 ]
    <> [ toNumber tally.horiz / 12.0, toNumber tally.vert / 12.0 ]
    <> [ toNumber (sizes 2) / 8.0, toNumber (sizes 3) / 6.0 ]
    <> [ if h 2 >= 9 then 1.0 else 0.0, let d = toNumber (h 2) / 12.0 in d * d ]
    <> map (\c -> toNumber (colour c) / 16.0) (0 .. (nColors - 1))
    <> [ toNumber (min 8 pot.best) / 8.0, toNumber (min 12 pot.ways) / 12.0 ]
    <> [ toNumber (min 6 chain) / 6.0, toNumber (min 12 cleared) / 12.0 ]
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
