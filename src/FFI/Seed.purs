-- | Trying out every jelly that could be dropped on a board, written in JavaScript: the
-- | CPUs that read far do it for many hundred boards in one choice, and in PureScript that
-- | takes some ten times as long.
module FFI.Seed (longestChainBy) where

import Data.Function.Uncurried (Fn7)

-- | `runFn7 longestChainBy cols rows firstRow colours garbage groupSize grid`: the longest
-- | chain that one jelly dropped on top of a column would set off. `grid` holds the colour
-- | of each cell row by row, -1 for none.
foreign import longestChainBy :: Fn7 Int Int Int Int Int Int (Array Int) Int
