module FFI.Samples (encode, decode) where

foreign import encode :: forall a. Array a -> String
foreign import decode :: forall a. String -> Array a
