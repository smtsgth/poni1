-- | Trying placements on a plain grid of colours, without the animation state.
module Jelly.AI.Sim
  ( IGrid, Move, Result
  , moves, toI, at, heights, place
  ) where

import Prelude

import Data.Array (all, concatMap, filter, foldl, length, replicate, updateAt, (!!), (..))
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Jelly.Core (Cell, Grid, byColumns, clearedBy, colOf, cols, colourGroups, dxOf, ix, rowOf, rows)
import Jelly.Score (clearScore)

-- | Where a pair goes: the column of its first jelly and its rotation.
type Move = { x :: Int, r :: Int }

-- | Colours only: -1 for an empty cell.
type IGrid = Array Int

-- | What a placement leads to: the grid left, chains made, jellies cleared, points earned
-- | and the sizes of the groups of one colour left on the grid.
type Result = { g :: IGrid, chain :: Int, cleared :: Int, points :: Int, sizes :: Array Int }

moves :: Array Move
moves = concatMap (\r -> concatMap (\x -> let cx = x + dxOf r in if cx >= 0 && cx < cols then [ { x, r } ] else []) (0 .. (cols - 1))) (0 .. 3)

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

-- | Play out the chains on a grid: the grid left, chains made, jellies cleared and points earned.
runChains :: IGrid -> Result
runChains g0 = go g0 0 0 0
  where
  go g chain cleared points =
    let
      groups = colourGroups (at g)
      gs = filter (\gp -> length gp >= 4) groups
    in
      if length gs == 0 then { g, chain, cleared, points, sizes: map length groups }
      else
        let
          g' = collapse (foldl (\a i -> fromMaybe a (updateAt i (-1) a)) g (clearedBy (at g) gs))
        in
          go g' (chain + 1) (cleared + sum (map length gs)) (points + clearScore (chain + 1) (map (\gp -> { size: length gp, color: at g (fromMaybe 0 (map colOf (gp !! 0))) (fromMaybe 0 (map rowOf (gp !! 0))) }) gs))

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
