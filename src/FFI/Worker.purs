-- | Minimal Web Worker bindings: strings go in and out. `Jelly.Protocol` says what is in them.
module FFI.Worker where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)

foreign import data Worker :: Type

-- ---- on the page ----

foreign import spawnImpl :: String -> Effect (Nullable Worker)
foreign import post :: Worker -> String -> Effect Unit
foreign import onMessage :: Worker -> (String -> Effect Unit) -> Effect Unit
foreign import onError :: Worker -> Effect Unit -> Effect Unit
foreign import terminate :: Worker -> Effect Unit
foreign import cores :: Effect Int

-- | Start the worker script, or Nothing where the browser will not (a page opened from a file).
spawn :: String -> Effect (Maybe Worker)
spawn url = toMaybe <$> spawnImpl url

-- ---- inside a worker ----

foreign import onRequest :: (String -> Effect Unit) -> Effect Unit
foreign import reply :: String -> Effect Unit

-- ---- a list of records in one string ----

-- | As JSON, with numbers rounded to four places. What cannot be read gives an empty list.
foreign import pack :: forall r. Array (Record r) -> String
foreign import unpack :: forall r. String -> Array (Record r)
