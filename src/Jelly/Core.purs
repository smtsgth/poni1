-- | Shared types, constants and grid helpers.
module Jelly.Core where

import Prelude

import Control.Monad.ST (run, while)
import Control.Monad.ST.Ref as STRef
import Data.Array (filter, length, replicate, snoc, (!!), (..))
import Data.Unfoldable (unfoldr)
import Data.Array.ST as STA
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Int.Bits ((.&.))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))

cols :: Int
cols = 6

-- | Row 0 is hidden above the visible board.
rows :: Int
rows = 13

garb :: Int
garb = 5

nColors :: Int
nColors = 4

type Cell = { c :: Int, oy :: Number, vy :: Number, sq :: Number, pop :: Boolean }

type Grid = Array (Maybe Cell)

type Pair = { a :: Int, b :: Int }

type Piece = { x :: Int, y :: Int, r :: Int, a :: Int, b :: Int }

data Phase = Idle | Fall | Settle | Pop | Dead

derive instance eqPhase :: Eq Phase

type Particle = { x :: Number, y :: Number, vx :: Number, vy :: Number, l :: Number, r :: Number, c :: Int }

type FText = { x :: Number, y :: Number, t :: Number, s :: String }

type AiPlan = { x :: Int, r :: Int, t :: Number, tries :: Int }

type Board =
  { idx :: Int
  , cpu :: Maybe Int -- CPU strength 0..2, or Nothing for a person
  , grid :: Grid
  , cur :: Maybe Piece
  , phase :: Phase
  , qi :: Int
  , score :: Int
  , chain :: Int
  , maxChain :: Int
  , acc :: Number
  , lockT :: Number
  , lockMoves :: Int
  , soft :: Boolean
  , popT :: Number
  , pending :: Int
  , carry :: Int
  , garbDone :: Boolean
  , alive :: Boolean
  , target :: Int
  , parts :: Array Particle
  , texts :: Array FText
  , ai :: Maybe AiPlan
  , seed :: Int
  }

newCell :: Int -> Cell
newCell c = { c, oy: 0.0, vy: 0.0, sq: 0.0, pop: false }

emptyGrid :: Grid
emptyGrid = replicate (cols * rows) Nothing

ix :: Int -> Int -> Int
ix x y = y * cols + x

inside :: Int -> Int -> Boolean
inside x y = x >= 0 && x < cols && y >= 0 && y < rows

cellAt :: Grid -> Int -> Int -> Maybe Cell
cellAt g x y
  | inside x y = fromMaybe Nothing (g !! ix x y)
  | otherwise = Nothing

colorAt :: Grid -> Int -> Int -> Int
colorAt g x y = case cellAt g x y of
  Just c -> c.c
  Nothing -> -1

dxOf :: Int -> Int
dxOf r = case r of
  1 -> 1
  3 -> -1
  _ -> 0

dyOf :: Int -> Int
dyOf r = case r of
  0 -> -1
  2 -> 1
  _ -> 0

dirs :: Array (Tuple Int Int)
dirs = [ Tuple 1 0, Tuple (-1) 0, Tuple 0 1, Tuple 0 (-1) ]

-- | Connected regions of the grid from row `top` down: a region grows from any
-- | `member` cell to the neighbours `joined` to it. Cells are listed by cell index.
regions :: Int -> (Int -> Int -> Boolean) -> (Int -> Int -> Int -> Int -> Boolean) -> Array (Array Int)
regions top member joined = run do
  seen <- STA.unsafeThaw (replicate (cols * rows) false)
  res <- STRef.new []
  for_ (top .. (rows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> do
    s <- STA.peek (ix x y) seen
    when (s /= Just true && member x y) do
      _ <- STA.poke (ix x y) true seen
      stack <- STA.unsafeThaw [ ix x y ]
      grp <- STRef.new []
      while (map (_ > 0) (STA.length stack)) do
        mi <- STA.pop stack
        for_ mi \i -> do
          _ <- STRef.modify (_ `snoc` i) grp
          let px = i `mod` cols
          let py = i / cols
          for_ dirs \(Tuple ddx ddy) -> do
            let qx = px + ddx
            let qy = py + ddy
            when (qx >= 0 && qx < cols && qy >= top && qy < rows && joined px py qx qy) do
              sq <- STA.peek (ix qx qy) seen
              when (sq /= Just true) do
                _ <- STA.poke (ix qx qy) true seen
                void $ STA.push (ix qx qy) stack
      g <- STRef.read grp
      void $ STRef.modify (_ `snoc` g) res
  STRef.read res

-- | Groups of 4 or more same-coloured (non-garbage) cells in the visible rows.
findGroups :: (Int -> Int -> Int) -> Array (Array Int)
findGroups col = filter (\g -> length g >= 4) (regions 1 member joined)
  where
  member x y = let c = col x y in c >= 0 && c /= garb
  joined x y qx qy = col qx qy == col x y

-- | Small deterministic random generator: returns the next seed and a number in [0,1).
nextRand :: Int -> Tuple Int Number
nextRand s =
  let
    s' = (s * 1103515245 + 12345) .&. 2147483647
  in
    Tuple s' (toNumber s' / 2147483648.0)

-- | The first n numbers from `nextRand` starting at `seed`.
randoms :: Int -> Int -> Array Number
randoms seed n = unfoldr next (Tuple seed n)
  where
  next (Tuple s k)
    | k <= 0 = Nothing
    | otherwise = let Tuple s' v = nextRand s in Just (Tuple v (Tuple s' (k - 1)))
