-- | Loops that run very many times, written in JavaScript. The tactics CPU runs its network
-- | some hundred times for one choice (as PureScript closures that is some sixty times
-- | slower), and a CPU that reads far tries every jelly that could be dropped on many hundred
-- | boards (some ten times slower).
module FFI.Loops (base64Bytes, floats, layers, dropsBy) where

import Data.ArrayBuffer.Types (ArrayBuffer)
import Data.Function.Uncurried (Fn7)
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

-- | `runFn7 dropsBy cols rows firstRow colours garbage groupSize grid`: of the jellies that
-- | could be dropped on top of a column, the longest chain one sets off (`best`) and how many
-- | set off two links or more (`ways`). `grid` holds the colour of each cell row by row, -1
-- | for none.
foreign import dropsBy :: Fn7 Int Int Int Int Int Int (Array Int) { best :: Int, ways :: Int }
