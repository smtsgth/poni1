module FFI.Audio where

import Prelude

import Effect (Effect)

foreign import init :: Effect Unit
foreign import ready :: Effect Boolean
foreign import now :: Effect Number
foreign import suspend :: Effect Unit
foreign import resume :: Effect Unit
foreign import setVolume :: Number -> Effect Unit
-- | frequency, duration, oscillator type, volume, pitch slide factor (0 = none)
foreign import tone :: Number -> Number -> String -> Number -> Number -> Effect Unit
foreign import loadInsts :: Array String -> Effect Unit -> Effect Unit -> Effect Unit
-- | instrument, midi note, start time, duration, velocity, pan
foreign import note :: String -> Int -> Number -> Number -> Number -> Number -> Effect Unit
-- | "k" kick, "s" snare, "h" hat
foreign import drum :: String -> Number -> Number -> Effect Unit
