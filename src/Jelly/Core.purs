-- | Shared types, the board's shape, grid helpers and the scoring rules. The numbers
-- | of the rules themselves (points, group size, garbage) are in `Jelly.Config`.
-- |
-- | The board is a flat array of `cols * rows` cells (`Grid`), row by row from the top:
-- | the cell at column x, row y is at index `ix x y = y * cols + x`. Row 0 is above the
-- | visible board, where new pairs appear; rows 1-12 are what the player sees. An empty
-- | cell is `Nothing`. Colours are numbers: 0-3 are jellies (`nColors`), 5 (`garb`) is
-- | garbage, which never joins a group but vanishes when a group clears beside it.
module Jelly.Core where

import Prelude

import Control.Monad.ST (run, while)
import Data.Array (concat, concatMap, filter, foldl, length, mapMaybe, modifyAt, nub, range, replicate, sortBy, unsafeIndex, updateAt, (!!), (..))
import Data.Unfoldable (unfoldr)
import Data.Array.ST as STA
import Data.Foldable (for_, sum)
import Data.Int (floor, toNumber)
import Data.Int.Bits ((.&.))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)
import Jelly.Config (chainBonus, chainBonusMax, colourBonus, colourBonusMax, groupBonusMax, groupSize, pointsPerGarbage, pointsPerJelly)

-- | Columns of the board.
cols :: Int
cols = 6

-- | Row 0 is hidden above the visible board.
rows :: Int
rows = 13

-- | The colour number of garbage.
garb :: Int
garb = 5

-- | How many jelly colours there are in play.
nColors :: Int
nColors = 4

-- | The first row the player sees (the rows above it are hidden).
firstRow :: Int
firstRow = 1

-- | The rows the player sees.
visibleRows :: Int
visibleRows = rows - firstRow

-- | Where a new pair appears (its pivot); a jelly already there loses the game.
spawnX :: Int
spawnX = 2

-- | The row of the pivot when a pair appears: the first one the player sees.
spawnY :: Int
spawnY = firstRow

-- | How many ways a pair can be turned.
turns :: Int
turns = 4

-- | One jelly: colour `c`; `oy` how far (in rows, negative) it is still above its place
-- | and `vy` its falling speed; `sq` the squash left from landing (1 down to 0); `pop`
-- | marks it as vanishing.
type Cell = { c :: Int, oy :: Number, vy :: Number, sq :: Number, pop :: Boolean }

-- | The cells of a board, row by row from the top (`ix`); Nothing for an empty one.
type Grid = Array (Maybe Cell)

-- | The two colours of a pair: `a` is the one the player steers (the pivot), `b` the other.
type Pair = { a :: Int, b :: Int }

-- | Pairs as a plain list of colours, two for each, and back again.
coloursOf :: Array Pair -> Array Int
coloursOf = concatMap (\p -> [ p.a, p.b ])

-- | Two colours at a time, back into pairs (a colour left over at the end is dropped).
pairsOf :: Array Int -> Array Pair
pairsOf cs = mapMaybe (\i -> { a: _, b: _ } <$> cs !! (2 * i) <*> cs !! (2 * i + 1)) (range 0 (length cs / 2 - 1))

-- ---- one item of a list ----

-- | A list with item `i` replaced (the same list if there is no such item).
setAt :: forall a. Int -> a -> Array a -> Array a
setAt i x xs = fromMaybe xs (updateAt i x xs)

-- | A list with item `i` changed (the same list if there is no such item).
changeAt :: forall a. Int -> (a -> a) -> Array a -> Array a
changeAt i change xs = fromMaybe xs (modifyAt i change xs)

-- ---- choosing from a list ----

-- | Highest first by a measure (equals stay in their order).
bestFirst :: forall a. (a -> Number) -> Array a -> Array a
bestFirst value = sortBy (comparing (negate <<< value))

-- | The highest by a measure (the first of equals); Nothing from an empty list.
bestBy :: forall a. (a -> Number) -> Array a -> Maybe a
bestBy value = foldl (\best x -> if maybe true (\b -> value x > value b) best then Just x else best) Nothing

-- | Element `i`, which the caller knows to be there: for loops that run many thousand times.
sure :: forall a. Array a -> Int -> a
sure xs i = unsafePartial (unsafeIndex xs i)

-- ---- random numbers ----

-- | Draws the second colour of a pair out of the same random number as the first.
secondColourMix :: Number
secondColourMix = 7.0

-- | A pair from a random number in [0,1).
pairFrom :: Number -> Pair
pairFrom r = { a: floor (r * toNumber nColors) `mod` nColors, b: floor (r * toNumber nColors * secondColourMix) `mod` nColors }

-- | The pair in hand: pivot jelly at column `x`, row `y`, turned by `r` (0 = the other jelly
-- | above, 1 = to the right, 2 = below, 3 = to the left; see `dxOf`/`dyOf`).
type Piece = { x :: Int, y :: Int, r :: Int, a :: Int, b :: Int }

-- | What a board is doing: nothing yet, a pair falling, cells settling, jellies popping,
-- | or lost. See `Jelly.Logic` for how they follow one another.
data Phase = Idle | Fall | Settle | Pop | Dead

derive instance eqPhase :: Eq Phase

-- | A light that flies off a popped jelly. `k` is its shape (0 orb with a trail,
-- | 1 star, 2 expanding ring), `w` how much its path curves, `d` the ms left
-- | before it sets off and `life` how long it lasts in ms.
type Particle =
  { x :: Number, y :: Number, vx :: Number, vy :: Number
  , l :: Number, r :: Number, c :: Int, k :: Int
  , w :: Number, d :: Number, life :: Number
  }

-- | A chain word (such as "2れんさ") floating up from a spot, `t` ms old, with text `s`.
type FText = { x :: Number, y :: Number, t :: Number, s :: String }

-- | A CPU's chosen placement and how far it has got. `feat` describes the board
-- | the placement leads to, for the neural CPU (empty for the others). `presses` counts the
-- | keys pressed for this pair and `seen` the garbage that was waiting when the tactics
-- | chose: with more of it, they choose again.
type AiPlan = { x :: Int, r :: Int, t :: Number, tries :: Int, feat :: Array Number, presses :: Int, seen :: Int }

-- | One step of experience for the neural CPU: the board it aimed for, what it
-- | earned before its next choice, and the board it aimed for then (Nothing when it lost).
type Experience = { feat :: Array Number, reward :: Number, next :: Maybe (Array Number) }

-- | What the neural CPU aimed for at its last choice, and the score then.
type Aim = { feat :: Array Number, score :: Int }

-- | Everything about one player's board. `cpu` is the CPU's level, or Nothing for a
-- | person. `qi` counts the pairs taken (it indexes its queue). `score`, `chain` (now)
-- | and `maxChain` (best). `acc` is time collected towards the next row of fall, `lockT`
-- | how long the pair has rested and `lockMoves` how often a move has delayed locking.
-- | `soft` is the down key. `popT` how long the popping has gone on. `pending` is garbage
-- | on its way to this board and `carry` points not yet turned into garbage. `held` is garbage
-- | this chain has earned but is too short to send yet (連鎖縛り, `Jelly.Logic`). `target` is
-- | the rival this board last attacked. `ai` is the CPU's plan for the pair in hand and
-- | `aim` what it aimed for last time (for learning). `seed` drives this board's randomness.
type Board =
  { idx :: Int
  , cpu :: Maybe Int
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
  , held :: Int
  , garbDone :: Boolean
  , alive :: Boolean
  , target :: Int
  , parts :: Array Particle
  , texts :: Array FText
  , ai :: Maybe AiPlan
  , aim :: Maybe Aim
  , seed :: Int
  }

-- | A jelly of colour `c`, resting.
newCell :: Int -> Cell
newCell c = { c, oy: 0.0, vy: 0.0, sq: 0.0, pop: false }

-- | A board with nothing on it.
emptyGrid :: Grid
emptyGrid = replicate (cols * rows) Nothing

-- | Index of column x, row y in a grid.
ix :: Int -> Int -> Int
ix x y = y * cols + x

-- | Column and row of a cell index.
colOf :: Int -> Int
colOf i = i `mod` cols

-- | The row of a cell index (0 is the hidden one at the top).
rowOf :: Int -> Int
rowOf i = i / cols

-- | Every cell index, top row first.
allCells :: Array Int
allCells = 0 .. (cols * rows - 1)

-- | Whether (x, y) is on the board.
inside :: Int -> Int -> Boolean
inside x y = x >= 0 && x < cols && y >= 0 && y < rows

-- | The jelly at column x, row y (Nothing if empty or outside the board).
cellAt :: Grid -> Int -> Int -> Maybe Cell
cellAt g x y
  | inside x y = cellIx g (ix x y)
  | otherwise = Nothing

-- | The cell at a cell index.
cellIx :: Grid -> Int -> Maybe Cell
cellIx g i = fromMaybe Nothing (g !! i)

-- | The colour at x, y (-1 if there is nothing there).
colorAt :: Grid -> Int -> Int -> Int
colorAt g x y = case cellAt g x y of
  Just c -> c.c
  Nothing -> -1

-- | Sideways offset of the second jelly from the pivot for rotation `r`.
dxOf :: Int -> Int
dxOf r = case r of
  1 -> 1
  3 -> -1
  _ -> 0

-- | Vertical offset (-1 = above, 1 = below) of the second jelly for rotation `r`.
dyOf :: Int -> Int
dyOf r = case r of
  0 -> -1
  2 -> 1
  _ -> 0

-- | Which way to turn a pair from rotation `r` towards `wanted`: -1 when that is one turn
-- | away, else 1.
turnTowards :: Int -> Int -> Int
turnTowards wanted r = if (wanted - r + turns) `mod` turns == turns - 1 then -1 else 1

-- | Where a pair may end up when it is turned by `dir` (1 or -1), the first that fits being
-- | taken: turned in place, nudged away from the wall or up, and finally a half turn (so a
-- | pair between walls or stacks can still turn).
turned :: forall r. Int -> { x :: Int, y :: Int, r :: Int | r } -> Array { x :: Int, y :: Int, r :: Int | r }
turned dir p =
  let
    next = (p.r + dir + turns) `mod` turns
    half = (p.r + turns / 2) `mod` turns
  in
    -- in place; pushed off the wall or the pile beside it; pushed up off the ground
    [ p { r = next }
    , p { r = next, x = p.x - dxOf next }
    , p { r = next, y = p.y - dyOf next }
    -- no room to either side: right over, if need be one row up
    , p { r = half }
    , p { r = half, y = p.y - 1 }
    ]

-- | The four directions: right, left, down, up.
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
  -- (changed in place, inside `run`: this is done for every frame and every placement)
  seen <- STA.unsafeThaw (replicate (cols * rows) false)
  res <- STA.new
  for_ (top .. (rows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> do
    s <- STA.peek (ix x y) seen
    when (s /= Just true && member x y) do
      _ <- STA.poke (ix x y) true seen
      -- a cell not seen yet begins a group; it grows until no cell is left to look around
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
            -- a neighbour on the board that belongs to this one joins, once
            when (qx >= 0 && qx < cols && qy >= top && qy < rows && joined px py qx qy) do
              sq <- STA.peek (ix qx qy) seen
              when (sq /= Just true) do
                _ <- STA.poke (ix qx qy) true seen
                void $ STA.push (ix qx qy) stack
      g <- STA.unsafeFreeze grp
      void $ STA.push g res
  STA.unsafeFreeze res

-- | Groups of `groupSize` or more same-coloured (non-garbage) cells in the visible rows.
findGroups :: (Int -> Int -> Int) -> Array (Array Int)
findGroups col = filter (\g -> length g >= groupSize) (regions firstRow member joined)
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
  garbageAt (Tuple x y) = if y >= firstRow && col x y == garb then Just (ix x y) else Nothing

-- | The multiplier and increment of `nextRand` (those of the classic C library).
randMultiplier :: Int
randMultiplier = 1103515245

-- | What `nextRand` adds.
randIncrement :: Int
randIncrement = 12345

-- | A seed is 31 bits, and one past its largest value (to scale it to [0,1)).
randMask :: Int
randMask = 2147483647

-- | One more than the largest seed, so that a seed divided by it is always below 1.
randRange :: Number
randRange = 2147483648.0

-- | Small deterministic random generator: returns the next seed and a number in [0,1).
nextRand :: Int -> Tuple Int Number
nextRand s =
  let
    s' = (s * randMultiplier + randIncrement) .&. randMask
  in
    Tuple s' (toNumber s' / randRange)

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

-- | Points for the groups cleared at chain number `chain` (1 for the first):
-- | `pointsPerJelly` per jelly, times the sum of three bonuses (at least 1): the chain
-- | table, one for big groups and one for several colours at once.
-- | Longer chains, bigger groups and more colours at once multiply the points.
clearScore :: Int -> Array Cleared -> Int
clearScore chain groups = n * pointsPerJelly * max 1 bonus
  where
  n = sum (map _.size groups)
  bonus = fromMaybe chainBonusMax (chainBonus !! (chain - 1))
    + sum (map (\gp -> if gp.size > groupSize then min groupBonusMax (gp.size - (groupSize - 1)) else 0) groups)
    + fromMaybe colourBonusMax (colourBonus !! length (nub (map _.color groups)))

-- | Garbage sent for `points` (last time's leftover included), one jelly per `pointsPerGarbage`
-- | of them, and the points left over, which carry over to the next time. Nothing is sent when playing alone.
garbageFor :: Boolean -> Int -> { send :: Int, carry :: Int }
garbageFor versus points
  | versus = { send: points / pointsPerGarbage, carry: points `mod` pointsPerGarbage }
  | otherwise = { send: 0, carry: 0 }
