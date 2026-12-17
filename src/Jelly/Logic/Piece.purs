-- | The falling pair: where it can go, where it would land, and how it moves.
module Jelly.Logic.Piece
  ( childOf, ghostCells, grounded, inDanger
  , setCell, fits, move, rotate
  ) where

import Prelude

import Data.Array (filter, updateAt, (!!))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Tuple (Tuple(..))
import Jelly.Core (Board, Cell, Grid, Phase(..), Piece, cellAt, cols, dxOf, dyOf, ix, rows)

setCell :: Int -> Int -> Maybe Cell -> Grid -> Grid
setCell x y v g = fromMaybe g (updateAt (ix x y) v g)

childOf :: Piece -> Tuple Int Int
childOf p = Tuple (p.x + dxOf p.r) (p.y + dyOf p.r)

free :: Grid -> Int -> Int -> Boolean
free g x y = x >= 0 && x < cols && y < rows && (y < 0 || isNothing (cellAt g x y))

fits :: Grid -> Piece -> Boolean
fits g p = let Tuple cx cy = childOf p in free g p.x p.y && free g cx cy

grounded :: Board -> Boolean
grounded b = case b.cur of
  Nothing -> true
  Just c -> not (fits b.grid c { y = c.y + 1 })

-- | The lowest empty row of column `x` (-1 when the column is full).
landRow :: Grid -> Int -> Int
landRow g x = go (-1)
  where
  go y = if y + 1 < rows && isNothing (cellAt g x (y + 1)) then go (y + 1) else y

-- | Where each jelly of the falling pair would land if dropped now, with its colour.
ghostCells :: Board -> Array { x :: Int, y :: Int, c :: Int }
ghostCells b = case b.cur of
  Nothing -> []
  Just cur ->
    let
      Tuple cx _ = childOf cur
      ly = landRow b.grid cur.x
    in
      if cur.x == cx then
        let Tuple lower upper = if cur.r == 0 then Tuple cur.a cur.b else Tuple cur.b cur.a
        in [ { x: cur.x, y: ly, c: lower }, { x: cur.x, y: ly - 1, c: upper } ]
      else [ { x: cur.x, y: ly, c: cur.a }, { x: cx, y: landRow b.grid cx, c: cur.b } ]

-- | How far, in rows, the falling pair has slid towards the next row.

-- | The stack has reached just below the spawn point.
inDanger :: Board -> Boolean
inDanger b = isJust (cellAt b.grid 2 2) || isJust (cellAt b.grid 2 3)

touched :: Board -> Board
touched b = if grounded b && b.lockMoves < 15 then b { lockT = 0.0, lockMoves = b.lockMoves + 1 } else b

move :: Int -> Board -> Maybe Board
move d b = case b.cur of
  Just c | b.phase == Fall ->
    let p = c { x = c.x + d } in if fits b.grid p then Just (touched b { cur = Just p }) else Nothing
  _ -> Nothing

rotate :: Int -> Board -> Maybe Board
rotate dir b = case b.cur of
  Just c | b.phase == Fall ->
    let
      nr = (c.r + dir + 4) `mod` 4
      flip = (c.r + 2) `mod` 4
      tries =
        [ c { r = nr }
        , c { r = nr, x = c.x - dxOf nr }
        , c { r = nr, y = c.y - dyOf nr }
        , c { r = flip }
        , c { r = flip, y = c.y - 1 }
        ]
      ok = filter (\p -> p.y >= 0 && fits b.grid p) tries
    in
      case ok !! 0 of
        Just p -> Just (touched b { cur = Just p })
        Nothing -> Nothing
  _ -> Nothing
