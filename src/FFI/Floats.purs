-- | Loops over many numbers, written in JavaScript: the tactics CPU runs its network some
-- | hundred times for one choice, and as PureScript closures that is some sixty times slower.
module FFI.Floats (floats, layers) where

-- | The 32-bit floats written in a base64 text.
foreign import floats :: String -> Array Number

-- | `layers w hidden1 hidden2 inputs`: the number out of a network of two hidden layers. `w`
-- | holds the first layer's weights (all of one input's together), its offsets, the second
-- | layer's and its offsets, then the output's weights and offset. A unit passes what is
-- | positive and a fiftieth of the rest.
foreign import layers :: Array Number -> Int -> Int -> Array Number -> Number
