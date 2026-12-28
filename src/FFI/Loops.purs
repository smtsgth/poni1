-- | Loops that run very many times, written in JavaScript. The tactics CPU runs its network
-- | some hundred times for one choice (as PureScript closures that is some sixty times
-- | slower), and a CPU that reads far tries every jelly that could be dropped on many hundred
-- | boards (some ten times slower). Every CPU looks for groups on each board it could make,
-- | and the tactics play out some ten thousand chains for one choice.
module FFI.Loops (base64Bytes, floats, layers, groupsBy, without, dropsBy, Plane, flood, vanishing, squeezeP) where

import Data.ArrayBuffer.Types (ArrayBuffer)
import Data.Function.Uncurried (Fn4, Fn5, Fn7)
import Effect (Effect)

-- | The bytes written in a base64 text (an error if it is none): a song's instruments are some
-- | megabytes of it.
foreign import base64Bytes :: String -> Effect ArrayBuffer

-- | The 32-bit floats written in a base64 text.
foreign import floats :: String -> Array Number

-- | `layers leak w hidden1 hidden2 inputs`: the number out of a network of two hidden layers. `w`
-- | holds the first layer's weights (all of one input's together), its offsets, the second
-- | layer's and its offsets, then the output's weights and offset. A unit passes what is
-- | positive, and of the rest the share `leak`.
foreign import layers :: Number -> Array Number -> Int -> Int -> Array Number -> Number

-- | `runFn5 groupsBy cols rows firstRow garbage grid`: the groups of connected cells of one
-- | colour from row `firstRow` down, as lists of cell indexes (garbage belongs to none).
foreign import groupsBy :: Fn5 Int Int Int Int (Array Int) (Array (Array Int))

-- | `runFn4 without cols rows cells grid`: the grid once these cells have gone and every column
-- | has fallen to the bottom. A cell may be listed twice.
foreign import without :: Fn4 Int Int (Array Int) (Array Int) (Array Int)

-- | `runFn7 dropsBy cols rows firstRow colours garbage groupSize grid`: of the jellies that
-- | could be dropped on top of a column, the longest chain one sets off (`best`) and how many
-- | set off two links or more (`ways`). `grid` holds the colour of each cell row by row, -1
-- | for none.
foreign import dropsBy :: Fn7 Int Int Int Int Int Int (Array Int) { best :: Int, ways :: Int }

-- | A set of cells. Column x is the lower or upper half of `a` (x = 0, 1), `b` or `c`; bit h
-- | of a half is the cell h rows above the floor, bit 12 the hidden row.
type Plane = { a :: Int, b :: Int, c :: Int }

-- | `flood seed mask`: the cells of `mask` joined to `seed`.
foreign import flood :: Plane -> Plane -> Plane

-- | Cells of one colour (only visible ones are given) in groups of four or more: every such
-- | group has a cell with three neighbours, or two neighbouring cells with two, so joining from
-- | those finds them all.
foreign import vanishing :: Plane -> Plane

-- | `squeezeP cells gone`: the cells without those of `gone`, the ones above them moved down.
foreign import squeezeP :: Plane -> Plane -> Plane
