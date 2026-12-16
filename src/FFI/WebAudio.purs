-- | Minimal Web Audio bindings (no PureScript library exists for this API).
module FFI.WebAudio where

import Prelude

import Data.ArrayBuffer.Types (ArrayBuffer, Float32Array)
import Effect (Effect)
import Promise (Promise)

foreign import data AudioContext :: Type
foreign import data Node :: Type
foreign import data Param :: Type
foreign import data Buffer :: Type

foreign import newContext :: Effect AudioContext
foreign import resumeCtx :: AudioContext -> Effect Unit
foreign import suspendCtx :: AudioContext -> Effect Unit
foreign import currentTime :: AudioContext -> Effect Number
foreign import sampleRate :: AudioContext -> Number
foreign import destination :: AudioContext -> Node
foreign import createGain :: AudioContext -> Effect Node
foreign import createOscillator :: AudioContext -> Effect Node
foreign import createBufferSource :: AudioContext -> Effect Node
foreign import createBiquadFilter :: AudioContext -> Effect Node
foreign import createCompressor :: AudioContext -> Effect Node
foreign import createPanner :: AudioContext -> Effect Node
foreign import param :: String -> Node -> Param
foreign import setValue :: Param -> Number -> Effect Unit
foreign import setValueAtTime :: Param -> Number -> Number -> Effect Unit
foreign import linearRamp :: Param -> Number -> Number -> Effect Unit
foreign import expRamp :: Param -> Number -> Number -> Effect Unit
foreign import connect :: Node -> Node -> Effect Unit
foreign import setType :: Node -> String -> Effect Unit
foreign import setBuffer :: Node -> Buffer -> Effect Unit
foreign import start :: Node -> Number -> Effect Unit
foreign import stop :: Node -> Number -> Effect Unit
foreign import createBuffer :: AudioContext -> Int -> Effect Buffer
foreign import copyToChannel :: Buffer -> Float32Array -> Effect Unit
foreign import decodeAudioData :: AudioContext -> ArrayBuffer -> Effect (Promise Buffer)
