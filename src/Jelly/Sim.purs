-- | Trying placements, and measuring the boards they leave: what every CPU works with
-- | (`Jelly.AI`), on a plain grid of colours without the animation state.
-- |
-- |   * `moves` lists the placements of a pair, and `place` drops it there and plays the
-- |     chains out.
-- |   * `features` turns the board that is left into a list of numbers (what the neural CPU
-- |     sees of it), and `prior` into one: a rough sense of how good it is, which the
-- |     network only has to correct.
module Jelly.Sim
  ( IGrid, Move, Result
  , moves, toI, at, blocked, heights, place
  , nFeatures, features, prior
  , tallestAt, spawnFullAt, seedChainAt, seedWaysAt
  , longestSeed
  ) where

import Prelude

import Control.Monad.ST (ST, run, while)
import Data.Function.Uncurried (runFn7)
import Data.Array (all, filter, foldl, length, modifyAt, replicate, updateAt, (!!), (..))
import Data.Array.ST as STA
import Data.Array.ST.Partial as STP
import Data.Foldable (for_, maximum, sum)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import FFI.Loops (dropsBy)
import Jelly.Config (groupSize, nextTallFrom, nextTallPenalty, priorMax, priorMin, priorScale, sideLinkWorth, spawnTallFrom, spawnTallPenalty, stackLinkWorth, tallFrom, tallPenalty, threeBonus, unevenPenalty)
import Jelly.Core (Cell, Grid, byColumns, clearScore, clearedBy, colOf, cols, dxOf, firstRow, garb, ix, nColors, rowOf, rows, spawnX, spawnY, sure, turns, visibleRows)
import Partial.Unsafe (unsafePartial)

-- ---- placing a pair ----

-- | Where a pair goes: the column of its first jelly and its rotation.
type Move = { x :: Int, r :: Int }

-- | Colours only: -1 for an empty cell.
type IGrid = Array Int

-- | What a placement leads to: the grid left, chains made, jellies cleared, points earned
-- | and the groups of one colour left on the grid (as lists of cell indexes).
type Result = { g :: IGrid, chain :: Int, cleared :: Int, points :: Int, groups :: Array (Array Int) }

-- | Every placement of a pair: 4 rotations x the columns where both jellies fit
-- | (rotation 0/2 put them one over the other, 1/3 side by side, so 22 in all for 6 columns).
moves :: Array Move
moves = do
  r <- 0 .. (turns - 1)
  x <- 0 .. (cols - 1)
  let cx = x + dxOf r
  if cx >= 0 && cx < cols then [ { x, r } ] else []

-- | Strip a game grid down to colours (-1 = empty; garbage has its own colour number
-- | `garb`). The grid is a flat array, `ix x y` = cell index, rows counted from the top.
toI :: Grid -> IGrid
toI = map (\m -> case m of
  Just (c :: Cell) -> c.c
  Nothing -> -1)

-- | The colour at column `x`, row `y`; -1 for empty or outside the grid.
at :: IGrid -> Int -> Int -> Int
at g x y
  | x >= 0 && x < cols && y >= 0 && y < rows = fromMaybe (-1) (g !! ix x y)
  | otherwise = -1

-- | Whether the spot where pairs come in is taken, which loses the game.
blocked :: IGrid -> Boolean
blocked g = at g spawnX spawnY >= 0

-- | A grid with the colour `v` put at column x, row y.
set :: Int -> Int -> Int -> IGrid -> IGrid
set x y v g = fromMaybe g (updateAt (ix x y) v g)

-- | Lowest empty row of a column (-1 when full).
colTop :: IGrid -> Int -> Int
colTop g x = go (rows - 1)
  where
  go y
    | y < 0 = -1
    | at g x y < 0 = y
    | otherwise = go (y - 1)

-- | How many jellies stand in each column.
heights :: IGrid -> Array Int
heights g = map (\x -> rows - 1 - colTop g x) (0 .. (cols - 1))

-- | Let every column fall to the bottom.
collapse :: IGrid -> IGrid
collapse g = byColumns (-1) column
  where
  column x =
    let vals = filter (_ >= 0) (map (at g x) (0 .. (rows - 1)))
    in replicate (rows - length vals) (-1) <> vals

-- | Groups of same-coloured (non-garbage) cells in the visible rows, any size, as
-- | lists of cell indexes. Does what `Core.findGroups` does, on a plain grid, without
-- | bounds checks: this runs for every placement the CPU considers.
groupsOf :: IGrid -> Array (Array Int)
groupsOf g = run do
  seen <- STA.unsafeThaw (replicate (cols * rows) false)
  res <- STA.new
  for_ (firstRow .. (rows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> do
    let i0 = ix x y
        c = colourAt i0
    -- a cell not yet in a group begins one: take in its neighbours of the same colour, and theirs
    s0 <- seenAt seen i0
    when (not s0 && c >= 0 && c /= garb) do
      mark seen i0
      stack <- STA.unsafeThaw [ i0 ]
      grp <- STA.new
      let
        visit qx qy = when (qx >= 0 && qx < cols && qy >= firstRow && qy < rows) do
          let j = ix qx qy
          when (colourAt j == c) do
            sq <- seenAt seen j
            when (not sq) do
              mark seen j
              void $ STA.push j stack
      while (map (_ > 0) (STA.length stack)) do
        mi <- STA.pop stack
        for_ mi \i -> do
          void $ STA.push i grp
          let px = colOf i
          let py = rowOf i
          visit (px + 1) py
          visit (px - 1) py
          visit px (py + 1)
          visit px (py - 1)
      members <- STA.unsafeFreeze grp
      void $ STA.push members res
  STA.unsafeFreeze res
  where
  colourAt :: Int -> Int
  colourAt = sure g

  seenAt :: forall h. STA.STArray h Boolean -> Int -> ST h Boolean
  seenAt seen i = unsafePartial (STP.peek i seen)

  mark :: forall h. STA.STArray h Boolean -> Int -> ST h Unit
  mark seen i = void (unsafePartial (STP.poke i true seen))

-- | A cleared group with its size and colour (read from its first cell).
sized :: IGrid -> Array Int -> { size :: Int, color :: Int }
sized g gp = { size: length gp, color: at g (fromMaybe 0 (map colOf (gp !! 0))) (fromMaybe 0 (map rowOf (gp !! 0))) }

-- | Play out the chains on a grid: the grid left, chains made, jellies cleared and points earned.
runChains :: IGrid -> Result
runChains g0 = go g0 0 0 0
  where
  go g chain cleared points =
    let
      groups = groupsOf g
      gs = filter (\gp -> length gp >= groupSize) groups
    in
      if length gs == 0 then { g, chain, cleared, points, groups }
      else
        let
          g' = collapse (foldl (\a i -> fromMaybe a (updateAt i (-1) a)) g (clearedBy (at g) gs))
        in
          go g' (chain + 1) (cleared + sum (map length gs)) (points + clearScore (chain + 1) (map (sized g) gs))

-- | Drop a pair with its first jelly `a` at the move's column and rotation, then
-- | play out the chains. Nothing when the pair cannot get there or the column is full.
place :: IGrid -> Move -> Int -> Int -> Maybe Result
place g0 m a b = map runChains placed
  where
  cx = m.x + dxOf m.r
  lo = min spawnX (min m.x cx)
  hi = max spawnX (max m.x cx)
  -- the pair moves along the row it comes in at, so nothing may stand there on the way
  reachable = all (\x -> at g0 x spawnY < 0) (lo .. hi)
  placed
    | not reachable = Nothing
    | m.r == 0 || m.r == 2 =
        let
          y = colTop g0 m.x
          bottom = if m.r == 0 then a else b
          upper = if m.r == 0 then b else a
        in
          if y < firstRow then Nothing else Just (set m.x (y - 1) upper (set m.x y bottom g0))
    | otherwise =
        let
          y1 = colTop g0 m.x
          y2 = colTop g0 cx
        in
          if y1 < 0 || y2 < 0 then Nothing else Just (set cx y2 b (set m.x y1 a g0))

-- | What one more jelly could set off on a grid: the longest chain that any single jelly
-- | dropped on top of a column would make, and in how many of the (colour, column) cases a
-- | chain of two or more follows.
potential :: IGrid -> { best :: Int, ways :: Int }
potential = runFn7 dropsBy cols rows firstRow nColors garb groupSize

-- | The longest chain one more jelly could start on a grid.
longestSeed :: IGrid -> Int
longestSeed = _.best <<< potential

-- ---- measuring the board that is left ----

-- | How many numbers `features` gives. Layout (index: meaning), used by `prior` and
-- | the teacher's rating (`Jelly.AI`) by number:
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

-- | Same-colour pairs side by side (after the tallest, the total and the garbage).
sidePairsAt :: Int
sidePairsAt = tallestAt + 3

-- | Same-colour pairs one over the other.
stackPairsAt :: Int
stackPairsAt = sidePairsAt + 1

-- | Groups of three (those of two come just before).
threesAt :: Int
threesAt = stackPairsAt + 2

-- | The danger flag.
spawnFullAt :: Int
spawnFullAt = threesAt + 1

-- | The longest chain one more jelly could start (after the squared height and the colours).
seedChainAt :: Int
seedChainAt = spawnFullAt + 2 + nColors

-- | How many placements would chain.
seedWaysAt :: Int
seedWaysAt = seedChainAt + 1

-- ---- scales ----
-- What each count is divided by, so that features lie about 0 to 1. The network
-- learned with these, so changing them spoils trained weights.

-- | Heights and, as they happen to share it, counts of same-colour pairs.
heightScale :: Number
heightScale = toNumber visibleRows

-- | The total height: a full board is 1.
totalScale :: Number
totalScale = toNumber (visibleRows * cols)

-- | The garbage on the board.
garbageScale :: Number
garbageScale = 20.0

-- | The groups of two.
twosScale :: Number
twosScale = 8.0

-- | The groups of three.
threesScale :: Number
threesScale = 6.0

-- | The jellies of each colour.
colourScale :: Number
colourScale = 16.0

-- | Counts that stop mattering above these.
seedChainCap :: Int
seedChainCap = 8

-- | The ways to start a chain.
seedWaysCap :: Int
seedWaysCap = 12

-- | The links of the chain that led here.
chainCap :: Int
chainCap = 6

-- | The jellies that chain cleared.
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
  -- (in the order of the layout at `nFeatures`)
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
  pot = potential g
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

-- | A rough sense of how good a board is, from the numbers in `features`: neighbours of
-- | the same colour are good, tall or uneven stacks (above all in the middle) are bad.
-- | The network learns what this gets wrong.
prior :: Array Number -> Number
prior f = clip (toNumber (links - tall - centre - spread) / priorScale)
  where
  feature i = fromMaybe 0.0 (f !! i)
  -- back to counts of rows and pairs (groups of three come out doubled: see `threesScale`)
  raw i = feature i * heightScale
  clip v = max priorMin (min priorMax v)
  links = round (raw sidePairsAt * toNumber sideLinkWorth + raw stackPairsAt * toNumber stackLinkWorth + raw threesAt * threeBonus)
  tall = round (sum (map (\x -> tooHigh x tallFrom tallPenalty) (0 .. (cols - 1))))
  centre = round (tooHigh spawnX spawnTallFrom spawnTallPenalty + tooHigh (spawnX + 1) nextTallFrom nextTallPenalty)
  tooHigh x from penalty = max 0.0 (raw x - toNumber from) * toNumber penalty
  spread = round (sum (map (\i -> raw (cols + i) * unevenPenalty) (0 .. (cols - 2))))
