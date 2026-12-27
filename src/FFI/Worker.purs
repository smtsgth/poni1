-- | Minimal Web Worker bindings: strings go in and out. `Jelly.Protocol` says what is in them.
module FFI.Worker where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)

-- | A script that runs beside the page, on another processor if there is one.
foreign import data Worker :: Type

-- ---- on the page ----

-- | Start a script as a worker; null where the browser refuses. Use `spawn`.
foreign import spawnImpl :: String -> Effect (Nullable Worker)

-- | Send a worker a message.
foreign import post :: Worker -> String -> Effect Unit

-- | What to do with each message a worker sends (this replaces what was set before).
foreign import onMessage :: Worker -> (String -> Effect Unit) -> Effect Unit

-- | What to do when a worker breaks down or its script cannot be loaded.
foreign import onError :: Worker -> Effect Unit -> Effect Unit

-- | End a worker at once, in the middle of whatever it is doing.
foreign import terminate :: Worker -> Effect Unit

-- | How many processors the machine has, as far as the browser says (1 if it does not).
foreign import cores :: Effect Int

-- | Start the worker script, or Nothing where the browser will not (a page opened from a file).
spawn :: String -> Effect (Maybe Worker)
spawn url = toMaybe <$> spawnImpl url

-- ---- inside a worker ----

-- | What to do with each message from the page.
foreign import onRequest :: (String -> Effect Unit) -> Effect Unit

-- | Send the page a message.
foreign import reply :: String -> Effect Unit

-- ---- a list of records in one string ----

-- | As JSON, with numbers rounded to four places. What cannot be read gives an empty list.
foreign import pack :: forall r. Array (Record r) -> String

-- | Read such a text back.
foreign import unpack :: forall r. String -> Array (Record r)
