-- | CPU opponent: tries every placement (and, when stronger, the next pair too)
-- | and scores the resulting board.
module Jelly.AI (plan, Move, Traits, traits) where

import Prelude

import Data.Array (all, concatMap, filter, foldl, length, replicate, updateAt, (!!), (..))
import Data.Foldable (maximum, minimum, sum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Jelly.Core (AiPlan, Cell, Grid, Pair, Piece, byColumns, clearedBy, cols, dxOf, findGroups, garb, ix, nextRand, rows)

type Move = { x :: Int, r :: Int }

-- | How each CPU strength (0 weak .. 2 strong) plays: randomness added to its
-- | judgement, the pause before it starts moving, the time between its key
-- | presses (ms), and whether it drops the pair at once.
type Traits = { noise :: Number, delay :: Number, stepMs :: Number, hardDrop :: Boolean }

traits :: Int -> Traits
traits lv = case lv of
  0 -> { noise: 140.0, delay: 500.0, stepMs: 260.0, hardDrop: false }
  1 -> { noise: 40.0, delay: 280.0, stepMs: 130.0, hardDrop: false }
  _ -> { noise: 6.0, delay: 150.0, stepMs: 55.0, hardDrop: true }

type IGrid = Array Int

type Sim = { g :: IGrid, v :: Number, chain :: Int }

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

runChains :: IGrid -> { g :: IGrid, chain :: Int, cleared :: Int }
runChains g0 = go g0 0 0
  where
  go g chain cleared =
    let
      gs = findGroups (at g)
    in
      if length gs == 0 then { g, chain, cleared }
      else
        let
          g' = collapse (foldl (\a i -> fromMaybe a (updateAt i (-1) a)) g (clearedBy (at g) gs))
        in
          go g' (chain + 1) (cleared + sum (map length gs))

simPlace :: IGrid -> Move -> Int -> Int -> Int -> Boolean -> Maybe Sim
simPlace g0 m a b lv danger =
  let
    cx = m.x + dxOf m.r
    lo = min 2 (min m.x cx)
    hi = max 2 (max m.x cx)
    reachable = all (\x -> at g0 x 1 < 0) (lo .. hi)
    placed =
      if not reachable then Nothing
      else if m.r == 0 || m.r == 2 then
        let
          y = colTop g0 m.x
          bottom = if m.r == 0 then a else b
          upper = if m.r == 0 then b else a
        in
          if y < 1 then Nothing else Just (set m.x (y - 1) upper (set m.x y bottom g0))
      else
        let
          y1 = colTop g0 m.x
          y2 = colTop g0 cx
        in
          if y1 < 0 || y2 < 0 then Nothing else Just (set cx y2 b (set m.x y1 a g0))
  in
    case placed of
      Nothing -> Nothing
      Just g1 -> Just (score (runChains g1))
  where
  score r =
    let
      g = r.g
      hs = heights g
      h x = fromMaybe 0 (hs !! x)
      chainV
        | r.chain >= 2 = toNumber (r.chain * r.chain * 160 + r.cleared * 4)
        | r.chain == 1 = if danger || lv == 0 then 150.0 else -30.0
        | otherwise = 0.0
      dangerV = if danger then toNumber (r.chain * 300) else 0.0
      link x y =
        let
          c = at g x y
        in
          if c < 0 || c == garb then 0
          else (if x + 1 < cols && at g (x + 1) y == c then 10 else 0) + (if y + 1 < rows && at g x (y + 1) == c then 12 else 0)
      links = sum (concatMap (\y -> map (\x -> link x y) (0 .. (cols - 1))) (1 .. (rows - 1)))
      tall = sum (map (\x -> max 0 (h x - 7) * 25) (0 .. (cols - 1)))
      centre = max 0 (h 2 - 6) * 60 + max 0 (h 3 - 8) * 30
      spread = (fromMaybe 0 (maximum hs) - fromMaybe 0 (minimum hs)) * 4
      v = chainV + dangerV + toNumber (links - tall - centre - spread)
    in
      if at g 2 1 >= 0 then { g, v: -1.0e6, chain: r.chain } else { g, v, chain: r.chain }

-- | Pick a placement for the current pair.
plan :: Int -> Grid -> Piece -> Pair -> Int -> AiPlan
plan lv grid cur nx seed =
  let
    g0 = toI grid
    danger = (fromMaybe 0 (heights g0 !! 2)) >= 8
    tr = traits lv
    step acc m =
      case simPlace g0 m cur.a cur.b lv danger of
        Nothing -> acc
        Just r1 ->
          let
            Tuple s' n = nextRand acc.s
            v2 =
              if lv >= 1 && r1.chain == 0 then
                let
                  b2 = foldl (\best m2 -> case simPlace r1.g m2 nx.a nx.b lv danger of
                    Just r2 | r2.v > best -> r2.v
                    _ -> best) (-1.0e9) moves
                in
                  if b2 > -1.0e9 then r1.v * 0.5 + b2 * (if lv == 2 then 0.75 else 0.5) else r1.v
              else r1.v
            v = v2 + (n - 0.5) * tr.noise
          in
            if v > acc.best then { s: s', best: v, m: Just m } else acc { s = s' }
    res = foldl step { s: seed, best: -1.0e12, m: Nothing } moves
  in
    case res.m of
      Just m -> { x: m.x, r: m.r, t: -tr.delay, tries: 0 }
      Nothing -> { x: cur.x, r: cur.r, t: -tr.delay, tries: 6 }
