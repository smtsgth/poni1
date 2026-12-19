module FFI.Browser (gamepads, toDataURL, Raw, Weights, brainJson, brainsJson, parseBrains, Bytes, brainBytes, brainsBytes, download, downloadBytes, pickBrains) where

import Prelude

import Effect (Effect)
import Foreign (Foreign)
import Graphics.Canvas (CanvasElement)

-- | navigator.getGamepads(); entries may be null.
foreign import gamepads :: Effect (Array Foreign)

-- | The picture on a canvas as an image address.
foreign import toDataURL :: CanvasElement -> Effect String

-- | A network read from a file: name and games, then the network's own fields.
type Raw = { name :: String, games :: Int, inp :: Int, hid :: Int, w1 :: Array Number, b1 :: Array Number, w2 :: Array Number, b2 :: Number }

type Weights = { inp :: Int, hid :: Int, w1 :: Array Number, b1 :: Array Number, w2 :: Array Number, b2 :: Number }

-- | One brain as JSON text (format "purujelly-brain").
foreign import brainJson :: forall r. { name :: String, games :: Int, net :: Weights | r } -> String

-- | Several brains as one JSON text (format "purujelly-brains").
foreign import brainsJson :: forall r. Array { name :: String, games :: Int, net :: Weights | r } -> String

-- | The brains in a JSON text, one or many; anything malformed is left out.
foreign import parseBrains :: String -> Array Raw

-- | Hand the browser a text to save as a file of that name.
foreign import download :: String -> String -> Effect Unit

-- | Bytes of a file to write.
foreign import data Bytes :: Type

-- | One brain as a safetensors file (tensors w1, b1, w2, b2 in 32-bit floats).
foreign import brainBytes :: forall r. { name :: String, games :: Int, net :: Weights | r } -> Bytes

-- | Several brains as one safetensors file; tensors are named "0.w1", "1.w1" and so on.
foreign import brainsBytes :: forall r. Array { name :: String, games :: Int, net :: Weights | r } -> Bytes

foreign import downloadBytes :: String -> Bytes -> Effect Unit

-- | Let the player choose a file (JSON or safetensors), then give the brains in it.
foreign import pickBrains :: (Array Raw -> Effect Unit) -> Effect Unit
