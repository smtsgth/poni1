-- | Trying placements on a plain grid of colours, without the animation state.
module Jelly.AI.Sim
  ( IGrid, Move, Result
  , moves, toI, at, heights, place, potential
  ) where

import Prelude

import Control.Monad.ST (ST, run, while)
import Data.Array (all, concatMap, filter, foldl, length, mapWithIndex, nub, replicate, unsafeIndex, updateAt, (!!), (..))
import Data.Array.ST as STA
import Data.Array.ST.Partial as STP
import Data.Foldable (for_, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Jelly.Config (groupSize)
import Jelly.Core (Cell, Grid, byColumns, clearScore, clearedBy, colOf, cols, dxOf, firstRow, garb, ix, nColors, rowOf, rows, spawnX, spawnY, turns)
import Partial.Unsafe (unsafePartial)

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
-- | lists of cell indexes. Does what `Core.colourGroups` does, on a plain grid, without
-- | bounds checks: this runs for every placement the CPU considers.
groupsOf :: IGrid -> Array (Array Int)
groupsOf g = run do
  seen <- STA.unsafeThaw (replicate (cols * rows) false)
  res <- STA.new
  for_ (firstRow .. (rows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> do
    let i0 = ix x y
        c = colourAt i0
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
  colourAt i = unsafePartial (unsafeIndex g i)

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

-- | What one more jelly could set off on grid `g`, whose same-colour groups are
-- | `groups`: the longest chain that any single jelly dropped on top of a column
-- | would make, and in how many of the (colour, column) cases a chain of two or
-- | more follows. Only drops that join a group up to `groupSize` or more are played out,
-- | and only colours that already sit beside the landing spot can do that.
potential :: IGrid -> Array (Array Int) -> { best :: Int, ways :: Int }
potential g groups = foldl tally { best: 0, ways: 0 } (concatMap drops (0 .. (cols - 1)))
  where
  -- the group each cell belongs to, -1 for none, and how big each group is
  ids :: Array Int
  ids = run do
    arr <- STA.unsafeThaw (replicate (cols * rows) (-1))
    for_ (mapWithIndex (\k cells -> { k, cells }) groups) \gp -> for_ gp.cells \i -> void (STA.poke i gp.k arr)
    STA.unsafeFreeze arr
  sizes = map length groups
  -- a neighbouring cell's group when it holds colour c, else -1
  groupOf c x y
    | x >= 0 && x < cols && y < rows && at g x y == c = unsafePartial (unsafeIndex ids (ix x y))
    | otherwise = -1
  sizeOf k = if k < 0 then 0 else unsafePartial (unsafeIndex sizes k)
  drops x =
    let
      y = colTop g x
      beside = [ at g (x - 1) y, at g (x + 1) y, at g x (y + 1) ]
    in
      if y < firstRow then [] else map (chainFrom x y) (nub (filter (\c -> c >= 0 && c < nColors) beside))
  -- the chain made by a jelly of colour c landing at (x, y)
  chainFrom x y c =
    let
      a = groupOf c (x - 1) y
      b = groupOf c (x + 1) y
      d = groupOf c x (y + 1)
      total = 1 + sizeOf a + (if b /= a then sizeOf b else 0) + (if d /= a && d /= b then sizeOf d else 0)
    in
      if total >= groupSize then (runChains (set x y c g)).chain else 0
  tally t n = { best: max t.best n, ways: if n >= 2 then t.ways + 1 else t.ways }
