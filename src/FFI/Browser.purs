module FFI.Browser (gamepads, toDataURL, Raw, Weights, brainJson, brainsJson, parseBrains, download, pickText) where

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

-- | Let the player choose a file, then give its text.
foreign import pickText :: (String -> Effect Unit) -> Effect Unit
