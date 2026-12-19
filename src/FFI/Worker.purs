-- | Minimal Web Worker bindings, passing strings only.
module FFI.Worker where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)

foreign import data Worker :: Type

foreign import spawnImpl :: String -> Effect (Nullable Worker)
foreign import post :: Worker -> String -> Effect Unit
foreign import onMessage :: Worker -> (String -> Effect Unit) -> Effect Unit
foreign import onError :: Worker -> Effect Unit -> Effect Unit
foreign import terminate :: Worker -> Effect Unit
foreign import onRequest :: (String -> Effect Unit) -> Effect Unit
foreign import cores :: Effect Int
foreign import reply :: String -> Effect Unit

-- | Start the worker script, or Nothing where the browser will not (a page opened from a file).
spawn :: String -> Effect (Maybe Worker)
spawn url = toMaybe <$> spawnImpl url
