-- | Trying placements on a plain grid of colours, without the animation state.
module Jelly.AI.Sim
  ( IGrid, Move, Result
  , moves, toI, at, heights, place
  ) where

import Prelude

import Control.Monad.ST (ST, run, while)
import Data.Array (all, filter, foldl, length, replicate, unsafeIndex, updateAt, (!!), (..))
import Data.Array.ST as STA
import Data.Array.ST.Partial as STP
import Data.Foldable (for_, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Jelly.Core (Cell, Grid, byColumns, clearedBy, colOf, cols, dxOf, garb, ix, rowOf, rows)
import Partial.Unsafe (unsafePartial)
import Jelly.Score (clearScore)

-- | Where a pair goes: the column of its first jelly and its rotation.
type Move = { x :: Int, r :: Int }

-- | Colours only: -1 for an empty cell.
type IGrid = Array Int

-- | What a placement leads to: the grid left, chains made, jellies cleared, points earned
-- | and the sizes of the groups of one colour left on the grid.
type Result = { g :: IGrid, chain :: Int, cleared :: Int, points :: Int, sizes :: Array Int }

moves :: Array Move
moves = do
  r <- 0 .. 3
  x <- 0 .. (cols - 1)
  let cx = x + dxOf r
  if cx >= 0 && cx < cols then [ { x, r } ] else []

toI :: Grid -> IGrid
toI = map (\m -> case m of
  Just (c :: Cell) -> c.c
  Nothing -> -1)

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
  for_ (1 .. (rows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> do
    let i0 = ix x y
        c = colourAt i0
    s0 <- seenAt seen i0
    when (not s0 && c >= 0 && c /= garb) do
      mark seen i0
      stack <- STA.unsafeThaw [ i0 ]
      grp <- STA.new
      let
        visit qx qy = when (qx >= 0 && qx < cols && qy >= 1 && qy < rows) do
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
      gs = filter (\gp -> length gp >= 4) groups
    in
      if length gs == 0 then { g, chain, cleared, points, sizes: map length groups }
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
  lo = min 2 (min m.x cx)
  hi = max 2 (max m.x cx)
  reachable = all (\x -> at g0 x 1 < 0) (lo .. hi)
  placed
    | not reachable = Nothing
    | m.r == 0 || m.r == 2 =
        let
          y = colTop g0 m.x
          bottom = if m.r == 0 then a else b
          upper = if m.r == 0 then b else a
        in
          if y < 1 then Nothing else Just (set m.x (y - 1) upper (set m.x y bottom g0))
    | otherwise =
        let
          y1 = colTop g0 m.x
          y2 = colTop g0 cx
        in
          if y1 < 0 || y2 < 0 then Nothing else Just (set cx y2 b (set m.x y1 a g0))
