-- | Weight files: JSON and safetensors, read and written in the browser.
module FFI.Files
  ( Weights, Brain, Bytes
  , brainJson, brainsJson, parseBrains
  , brainBase64, parseBase64
  , brainBytes, brainsBytes
  , download, downloadBytes, pickBrains
  , syncGist
  ) where

import Prelude

import Effect (Effect)

-- | A network's numbers (`Jelly.Net`).
type Weights = { inp :: Int, hid :: Int, w1 :: Array Number, b1 :: Array Number, w2 :: Array Number, b2 :: Number }

-- | What is kept of a brain: its name, games and network.
type Brain = { name :: String, games :: Int, net :: Weights }

-- | One brain as JSON text for a file (format "neural-weights").
foreign import brainJson :: forall r. { name :: String, games :: Int, net :: Weights | r } -> String

-- | Several brains as one JSON text (format "neural-weights-list").
foreign import brainsJson :: Array Brain -> String

-- | The brains in a JSON text, one or many; anything malformed is left out.
foreign import parseBrains :: String -> Array Brain

-- | One brain as base64 text of a safetensors file in 64-bit numbers: how the app
-- | keeps and passes networks around, with nothing lost.
foreign import brainBase64 :: forall r. { name :: String, games :: Int, net :: Weights | r } -> String

-- | The brains in such a text; nothing when it is not one.
foreign import parseBase64 :: String -> Array Brain

-- | Bytes of a file to write.
foreign import data Bytes :: Type

-- | One brain as a safetensors file (tensors w1, b1, w2, b2), in 64-bit floats if asked for,
-- | else in 32-bit ones.
foreign import brainBytes :: forall r. Boolean -> { name :: String, games :: Int, net :: Weights | r } -> Bytes

-- | Several brains as one safetensors file; tensors are named "0.w1", "1.w1" and so on.
foreign import brainsBytes :: Boolean -> Array Brain -> Bytes

-- | Hand the browser a text, or bytes, to save as a file of that name.
foreign import download :: String -> String -> Effect Unit

-- | The same for bytes (safetensors files).
foreign import downloadBytes :: String -> Bytes -> Effect Unit

-- | Let the player choose a file (JSON or safetensors), then give the brains in it.
foreign import pickBrains :: (Array Brain -> Effect Unit) -> Effect Unit

-- | Share weights through the secret gist that holds a file of this name (made if there is none),
-- | as the owner of the token: by name, the copy with more games wins, both here and there. `done`
-- | gets the weights to store here and how many were sent, `failed` the status GitHub answered
-- | with (0: it could not be reached, 422: the file there cannot be read).
foreign import syncGist
  :: String
  -> String
  -> Array Brain
  -> ({ incoming :: Array Brain, sent :: Int } -> Effect Unit)
  -> (Int -> Effect Unit)
  -> Effect Unit
