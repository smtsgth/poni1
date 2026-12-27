-- | Minimal Web Audio bindings (no PureScript library exists for this API).
module FFI.WebAudio where

import Prelude

import Data.ArrayBuffer.Types (ArrayBuffer, Float32Array)
import Effect (Effect)
import Promise (Promise)

-- | The browser's audio engine: it makes the nodes and has the clock they are scheduled by.
foreign import data AudioContext :: Type

-- | One box of the audio graph: a source of sound, a gain, a filter, the speakers.
foreign import data Node :: Type

-- | A dial of a node that can be moved at set times, such as the "gain" of a gain node.
foreign import data Param :: Type

-- | Decoded sound that a source can play.
foreign import data Buffer :: Type

-- | Start an audio engine. A browser lets it sound only after the player has clicked or pressed
-- | a key.
foreign import newContext :: Effect AudioContext

-- | Let the clock and the sound go on.
foreign import resumeCtx :: AudioContext -> Effect Unit

-- | Hold the clock and all sound still.
foreign import suspendCtx :: AudioContext -> Effect Unit

-- | The audio clock, in seconds since the engine started.
foreign import currentTime :: AudioContext -> Effect Number

-- | How many samples a second the engine works with.
foreign import sampleRate :: AudioContext -> Number

-- | The speakers: where the graph ends.
foreign import destination :: AudioContext -> Node

-- | A node that makes what goes through it louder or softer.
foreign import createGain :: AudioContext -> Effect Node

-- | A source that sounds one steady wave (`setType` says which).
foreign import createOscillator :: AudioContext -> Effect Node

-- | A source that plays a buffer once.
foreign import createBufferSource :: AudioContext -> Effect Node

-- | A node that lets only part of the pitches through (`setType` says which part).
foreign import createBiquadFilter :: AudioContext -> Effect Node

-- | A node that holds loud passages down, so that many notes at once do not crackle.
foreign import createCompressor :: AudioContext -> Effect Node

-- | A node that puts a sound between the left and the right speaker.
foreign import createPanner :: AudioContext -> Effect Node

-- | The dial of this name on a node.
foreign import param :: String -> Node -> Param

-- | Set a dial now.
foreign import setValue :: Param -> Number -> Effect Unit

-- | Set a dial at a time of the audio clock (value, then time).
foreign import setValueAtTime :: Param -> Number -> Number -> Effect Unit

-- | Move a dial evenly from its last set value, to be at the value at the time.
foreign import linearRamp :: Param -> Number -> Number -> Effect Unit

-- | The same by equal ratios, as the ear hears loudness and pitch; it cannot reach 0.
foreign import expRamp :: Param -> Number -> Number -> Effect Unit

-- | Lead the sound of the first node into the second.
foreign import connect :: Node -> Node -> Effect Unit

-- | Choose the wave of an oscillator or the kind of a filter.
foreign import setType :: Node -> String -> Effect Unit

-- | Give a buffer source what it is to play.
foreign import setBuffer :: Node -> Buffer -> Effect Unit

-- | Let a source sound from this time on. A source can be started only once.
foreign import start :: Node -> Number -> Effect Unit

-- | End a source at this time; it is then thrown away.
foreign import stop :: Node -> Number -> Effect Unit

-- | An empty buffer of one channel with this many samples.
foreign import createBuffer :: AudioContext -> Int -> Effect Buffer

-- | Fill the buffer's one channel with samples (-1 to 1).
foreign import copyToChannel :: Buffer -> Float32Array -> Effect Unit

-- | Turn the bytes of a sound file (mp3) into a buffer; this takes a while.
foreign import decodeAudioData :: AudioContext -> ArrayBuffer -> Effect (Promise Buffer)
