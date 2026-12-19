-- | Shared types, constants, grid helpers and the scoring rules.
module Jelly.Core where

import Prelude

import Control.Monad.ST (run, while)
import Data.Array (concat, concatMap, filter, length, mapMaybe, nub, replicate, (!!), (..))
import Data.Unfoldable (unfoldr)
import Data.Array.ST as STA
import Data.Foldable (for_, sum)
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

-- | How long cleared jellies take to vanish unless the player changes it, in ms.
popMs :: Number
popMs = 520.0

-- | How long one row takes to fall unless the player changes it, in ms.
fallMs :: Number
fallMs = 150.0

type Cell = { c :: Int, oy :: Number, vy :: Number, sq :: Number, pop :: Boolean }

type Grid = Array (Maybe Cell)

type Pair = { a :: Int, b :: Int }

type Piece = { x :: Int, y :: Int, r :: Int, a :: Int, b :: Int }

data Phase = Idle | Fall | Settle | Pop | Dead

derive instance eqPhase :: Eq Phase

-- | A light that flies off a popped jelly. `k` is its shape (0 orb with a trail,
-- | 1 star, 2 expanding ring), `w` how much its path curves, `d` the ms left
-- | before it sets off and `life` how long it lasts in ms.
type Particle = { x :: Number, y :: Number, vx :: Number, vy :: Number, l :: Number, r :: Number, c :: Int, k :: Int, w :: Number, d :: Number, life :: Number }

type FText = { x :: Number, y :: Number, t :: Number, s :: String }

-- | A CPU's chosen placement and how far it has got. `feat` describes the board
-- | the placement leads to, for the neural CPU (empty for the others).
type AiPlan = { x :: Int, r :: Int, t :: Number, tries :: Int, feat :: Array Number }

-- | One step of experience for the neural CPU: the board it aimed for, what it
-- | earned before its next choice, and the board it aimed for then (Nothing when it lost).
type Experience = { feat :: Array Number, reward :: Number, next :: Maybe (Array Number) }

-- | What the neural CPU aimed for at its last choice, and the score then.
type Aim = { feat :: Array Number, score :: Int }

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
  , aim :: Maybe Aim
  , seed :: Int
  }

newCell :: Int -> Cell
newCell c = { c, oy: 0.0, vy: 0.0, sq: 0.0, pop: false }

emptyGrid :: Grid
emptyGrid = replicate (cols * rows) Nothing

ix :: Int -> Int -> Int
ix x y = y * cols + x

-- | Column and row of a cell index.
colOf :: Int -> Int
colOf i = i `mod` cols

rowOf :: Int -> Int
rowOf i = i / cols

-- | Every cell index, top row first.
allCells :: Array Int
allCells = 0 .. (cols * rows - 1)

inside :: Int -> Int -> Boolean
inside x y = x >= 0 && x < cols && y >= 0 && y < rows

cellAt :: Grid -> Int -> Int -> Maybe Cell
cellAt g x y
  | inside x y = fromMaybe Nothing (g !! ix x y)
  | otherwise = Nothing

-- | The cell at a cell index.
cellIx :: Grid -> Int -> Maybe Cell
cellIx g i = fromMaybe Nothing (g !! i)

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

-- | The four cells next to (x, y), which may lie outside the board.
neighbours :: Int -> Int -> Array (Tuple Int Int)
neighbours x y = map (\(Tuple dx dy) -> Tuple (x + dx) (y + dy)) dirs

-- | A grid built column by column: `column x` gives column x from top to bottom.
byColumns :: forall a. a -> (Int -> Array a) -> Array a
byColumns none column = map (\i -> fromMaybe none (columns !! colOf i >>= (_ !! rowOf i))) allCells
  where
  columns = map column (0 .. (cols - 1))

-- | Connected regions of the grid from row `top` down: a region grows from any
-- | `member` cell to the neighbours `joined` to it. Cells are listed by cell index.
regions :: Int -> (Int -> Int -> Boolean) -> (Int -> Int -> Int -> Int -> Boolean) -> Array (Array Int)
regions top member joined = run do
  seen <- STA.unsafeThaw (replicate (cols * rows) false)
  res <- STA.new
  for_ (top .. (rows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> do
    s <- STA.peek (ix x y) seen
    when (s /= Just true && member x y) do
      _ <- STA.poke (ix x y) true seen
      stack <- STA.unsafeThaw [ ix x y ]
      grp <- STA.new
      while (map (_ > 0) (STA.length stack)) do
        mi <- STA.pop stack
        for_ mi \i -> do
          _ <- STA.push i grp
          let px = colOf i
          let py = rowOf i
          for_ dirs \(Tuple ddx ddy) -> do
            let qx = px + ddx
            let qy = py + ddy
            when (qx >= 0 && qx < cols && qy >= top && qy < rows && joined px py qx qy) do
              sq <- STA.peek (ix qx qy) seen
              when (sq /= Just true) do
                _ <- STA.poke (ix qx qy) true seen
                void $ STA.push (ix qx qy) stack
      g <- STA.unsafeFreeze grp
      void $ STA.push g res
  STA.unsafeFreeze res

-- | Groups of 4 or more same-coloured (non-garbage) cells in the visible rows.
findGroups :: (Int -> Int -> Int) -> Array (Array Int)
findGroups = filter (\g -> length g >= 4) <<< colourGroups

-- | Groups of any size of same-coloured (non-garbage) cells in the visible rows.
colourGroups :: (Int -> Int -> Int) -> Array (Array Int)
colourGroups col = regions 1 member joined
  where
  member x y = let c = col x y in c >= 0 && c /= garb
  joined x y qx qy = col qx qy == col x y

-- | Cells removed when `groups` clear: the groups themselves plus garbage
-- | touching them in the visible rows. A cell may be listed twice.
clearedBy :: (Int -> Int -> Int) -> Array (Array Int) -> Array Int
clearedBy col groups = cells <> concatMap touching cells
  where
  cells = concat groups
  touching i = mapMaybe garbageAt (neighbours (colOf i) (rowOf i))
  garbageAt (Tuple x y) = if y >= 1 && col x y == garb then Just (ix x y) else Nothing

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

-- ---- points and garbage ----

-- | One group that cleared: how many jellies, and their colour.
type Cleared = { size :: Int, color :: Int }

chainTable :: Array Int
chainTable = [ 0, 8, 16, 32, 64, 96, 128, 160, 192, 224, 256, 288, 320, 352, 384, 416, 448, 480, 512 ]

-- | Points for the groups cleared at chain number `chain` (1 for the first).
-- | Longer chains, bigger groups and more colours at once multiply the points.
clearScore :: Int -> Array Cleared -> Int
clearScore chain groups = n * 10 * max 1 bonus
  where
  n = sum (map _.size groups)
  bonus = fromMaybe 512 (chainTable !! (chain - 1))
    + sum (map (\gp -> if gp.size > 4 then min 10 (gp.size - 3) else 0) groups)
    + fromMaybe 24 ([ 0, 0, 3, 6, 12, 24 ] !! length (nub (map _.color groups)))

-- | Garbage sent for `points` (including last time's leftover), and the new leftover.
-- | Nothing is sent when playing alone.
garbageFor :: Boolean -> Int -> { send :: Int, carry :: Int }
garbageFor versus points
  | versus = { send: points / 70, carry: points `mod` 70 }
  | otherwise = { send: 0, carry: 0 }
