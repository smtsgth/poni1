-- | Sound effects, sampled instruments and synthesized drums on Web Audio.
-- |
-- | The audio graph (made on the first use, `init`, since browsers only allow sound after
-- | a user gesture):
-- |   effects -> `sfx` gain (the effects volume) -> speakers
-- |   music (notes, drums) -> `out` gain (the music volume) -> compressor -> speakers
-- | All state is in one global `Ref` (`state`): the graph, the two volumes, the shared noise
-- | buffer and the loaded instruments. Every function is safe to call before `init` (it then
-- | does nothing) and errors are swallowed, so a missing audio device never stops the game.
-- |
-- | Three kinds of sound:
-- |   * `beep`: one short oscillator tone with a falling volume, for game effects.
-- |   * `note`: a sample of a real instrument (loaded by `loadInsts`), moved to the wanted
-- |     pitch by changing its playback rate.
-- |   * `drum`: a kick (a sine falling in pitch), a snare (noise plus a triangle) or a
-- |     hat (high-passed noise), made on the spot.
-- | How each of them sounds (pitches, levels, lengths) is set in `Jelly.SoundMix`.
module Jelly.Sound
  ( init
  , ready
  , now
  , suspend
  , resume
  , setVolume
  , setSfxVolume
  , beep
  , loadInsts
  , note
  , Drum(..)
  , drum
  ) where

import Prelude

import Control.Monad.Except (runExcept)
import Control.Monad.ST as ST
import Data.Array (foldl, length, replicate, sort, (!!))
import Data.Array.ST as STA
import Data.ArrayBuffer.Typed as TA
import Data.ArrayBuffer.Types (ArrayBuffer, Float32Array, Uint8Array)
import Data.Char (toCharCode)
import Data.Either (Either(..), either)
import Data.Float32 as F32
import Data.Foldable (for_)
import Data.Int (floor, fromString, toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (abs, pow)
import Data.String.CodeUnits (toCharArray)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..), fst)
import Data.UInt as UInt
import Effect (Effect)
import Effect.Aff (Aff, Fiber, joinFiber, launchAff, launchAff_, makeAff, nonCanceler, try)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Exception as Ex
import Effect.Random (random)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import FFI.WebAudio as W
import Foreign (Foreign, readString, unsafeToForeign)
import Foreign.Index (readProp)
import Foreign.Keys (keys)
import Jelly.Config (defaultSfxVolume, defaultVolume)
import Jelly.SoundMix (Beep, Wave(..), compRatio, compThreshold, hatNoise, instrument, kickSound, snareBody, snareNoise)
import Promise.Aff (toAffE)
import Web.DOM.Document (createElement)
import Web.DOM.Element (setAttribute)
import Web.DOM.Element as El
import Web.DOM.Node (appendChild)
import Web.Event.Event (EventType(..))
import Web.Event.EventTarget (addEventListener, eventListener)
import Web.HTML (window)
import Web.HTML.HTMLDocument (head, toDocument)
import Web.HTML.HTMLElement as HE
import Web.HTML.Window (document)

-- | The Web Audio objects: the context, the effects bus and the music bus.
type Graph = { ac :: W.AudioContext, sfx :: W.Node, out :: W.Node }

-- | The decoded notes of one instrument, by MIDI note number.
type Inst = { notes :: Array Int, buf :: Map Int W.Buffer }

type State =
  { graph :: Maybe Graph
  , vol :: Number
  , sfxVol :: Number
  , noise :: Maybe W.Buffer
  , insts :: Map String Inst
  , loading :: Map String (Fiber Unit)
  }

state :: Ref State
state = unsafePerformEffect $ Ref.new
  { graph: Nothing, vol: defaultVolume, sfxVol: defaultSfxVolume, noise: Nothing, insts: Map.empty, loading: Map.empty }

-- | A volume ramp ends here: an exponential ramp cannot reach 0.
silence :: Number
silence = 0.001

-- | A sound is stopped this long (s) after it has faded out.
stopTail :: Number
stopTail = 0.02

-- | A sampled note is stopped this long (s) after its release ends.
releaseTail :: Number
releaseTail = 0.05

-- | Seconds of noise made once for the snare and hat.
noiseSeconds :: Number
noiseSeconds = 0.4

withGraph :: (Graph -> Effect Unit) -> Effect Unit
withGraph f = Ref.read state >>= \s -> for_ s.graph f

-- | Run an action and ignore any error it throws.
quiet :: Effect Unit -> Effect Unit
quiet e = void (Ex.try e)

-- ---- context ----

-- | Build the audio graph (once) and start the context. The music bus runs through a
-- | compressor so that many notes at once do not clip.
init :: Effect Unit
init = quiet do
  s <- Ref.read state
  g <- case s.graph of
    Just g -> pure g
    Nothing -> do
      ac <- W.newContext
      sfx <- W.createGain ac
      W.setValue (W.param "gain" sfx) s.sfxVol
      W.connect sfx (W.destination ac)
      out <- W.createGain ac
      W.setValue (W.param "gain" out) s.vol
      comp <- W.createCompressor ac
      W.setValue (W.param "threshold" comp) compThreshold
      W.setValue (W.param "ratio" comp) compRatio
      W.connect out comp
      W.connect comp (W.destination ac)
      let g = { ac, sfx, out }
      Ref.modify_ (_ { graph = Just g }) state
      pure g
  W.resumeCtx g.ac

-- | Whether `init` has run.
ready :: Effect Boolean
ready = isJust <<< _.graph <$> Ref.read state

-- | The audio clock in seconds (0 before `init`); notes are scheduled against it.
now :: Effect Number
now = Ref.read state >>= \s -> maybe (pure 0.0) (W.currentTime <<< _.ac) s.graph

suspend :: Effect Unit
suspend = quiet $ withGraph (W.suspendCtx <<< _.ac)

resume :: Effect Unit
resume = quiet $ withGraph (W.resumeCtx <<< _.ac)

setVolume :: Number -> Effect Unit
setVolume v = do
  Ref.modify_ (_ { vol = v }) state
  withGraph \g -> W.setValue (W.param "gain" g.out) v

-- | The loudness of the sound effects (the music has its own, `setVolume`).
setSfxVolume :: Number -> Effect Unit
setSfxVolume v = do
  Ref.modify_ (_ { sfxVol = v }) state
  withGraph \g -> W.setValue (W.param "gain" g.sfx) v

-- ---- sound effects ----

waveName :: Wave -> String
waveName = case _ of
  Sine -> "sine"
  Triangle -> "triangle"
  Square -> "square"

-- | Play a beep. The volume falls exponentially to nearly zero, so there is no click at
-- | the end.
beep :: Beep -> Effect Unit
beep { hz: f, sec: d, wave: ty, vol: v, slide } = withGraph \g -> do
  o <- W.createOscillator g.ac
  gn <- W.createGain g.ac
  t <- W.currentTime g.ac
  W.setType o (waveName ty)
  W.setValueAtTime (W.param "frequency" o) f t
  when (slide > 0.0) $ W.expRamp (W.param "frequency" o) (f * slide) (t + d)
  W.setValueAtTime (W.param "gain" gn) v t
  W.expRamp (W.param "gain" gn) silence (t + d)
  W.connect o gn
  W.connect gn g.sfx
  W.start o t
  W.stop o (t + d + stopTail)

-- ---- sampled instruments ----

loadInst :: Graph -> String -> Aff Unit
loadInst g name = do
  inst <- fetchInst g.ac name
  liftEffect $ Ref.modify_ (\s -> s { insts = Map.insert name inst s.insts }) state

-- | Load instruments, then run one of the two callbacks.
loadInsts :: Array String -> Effect Unit -> Effect Unit -> Effect Unit
loadInsts names ok bad = do
  s <- Ref.read state
  case s.graph of
    Nothing -> bad
    Just g -> do
      fibers <- for names \name -> do
        cur <- Ref.read state
        case Map.lookup name cur.loading of
          Just f -> pure f
          Nothing -> do
            f <- launchAff (loadInst g name)
            Ref.modify_ (\x -> x { loading = Map.insert name f x.loading }) state
            pure f
      launchAff_ do
        r <- try (traverse joinFiber fibers)
        liftEffect $ either (const bad) (const ok) r

semitonesPerOctave :: Number
semitonesPerOctave = 12.0

-- | Play a sample: instrument name, MIDI note number, start time (audio clock), how long
-- | the key is held, velocity (0-1) and pan (-1 left to 1 right). The sample whose own
-- | note is nearest is used, sped up or slowed by 2^(semitones/12); after the key is
-- | released the sound fades out over the instrument's release time.
note :: String -> Int -> Number -> Number -> Number -> Number -> Effect Unit
note name m t dur vel pan = do
  s <- Ref.read state
  case s.graph, Map.lookup name s.insts of
    Just g, Just inst -> case inst.notes !! 0 of
      Nothing -> pure unit
      Just n0 -> do
        let
          base = foldl (\b n -> if abs (toNumber (n - m)) < abs (toNumber (b - m)) then n else b) n0 inst.notes
        for_ (Map.lookup base inst.buf) \buf -> do
          src <- W.createBufferSource g.ac
          W.setBuffer src buf
          W.setValue (W.param "playbackRate" src) (pow 2.0 (toNumber (m - base) / semitonesPerOctave))
          gn <- W.createGain g.ac
          let
            rel = (instrument name).rel
            lv = vel * (instrument name).lv
          W.setValueAtTime (W.param "gain" gn) lv t
          W.setValueAtTime (W.param "gain" gn) lv (t + dur)
          W.linearRamp (W.param "gain" gn) 0.0 (t + dur + rel)
          W.connect src gn
          if pan /= 0.0 then do
            p <- W.createPanner g.ac
            W.setValue (W.param "pan" p) pan
            W.connect gn p
            W.connect p g.out
          else W.connect gn g.out
          W.start src t
          W.stop src (t + dur + rel + releaseTail)
    _, _ -> pure unit

-- ---- drums ----

-- | `noiseSeconds` of white noise, made once and reused by the snare and hat.
noiseBuffer :: Graph -> Effect W.Buffer
noiseBuffer g = do
  s <- Ref.read state
  case s.noise of
    Just b -> pure b
    Nothing -> do
      let len = floor (W.sampleRate g.ac * noiseSeconds)
      xs <- for (replicate len unit) \_ -> map (\r -> F32.fromNumber' (r * 2.0 - 1.0)) random
      data_ :: Float32Array <- TA.fromArray xs
      b <- W.createBuffer g.ac len
      W.copyToChannel b data_
      Ref.modify_ (_ { noise = Just b }) state
      pure b

data Drum = Kick | Snare | Hat

derive instance eqDrum :: Eq Drum

-- | Play a drum at time t with volume v.
drum :: Drum -> Number -> Number -> Effect Unit
drum ty t v = withGraph \g ->
  if ty == Kick then do
    o <- W.createOscillator g.ac
    gn <- W.createGain g.ac
    W.setValueAtTime (W.param "frequency" o) kickSound.from t
    W.expRamp (W.param "frequency" o) kickSound.to (t + kickSound.sweep)
    W.setValueAtTime (W.param "gain" gn) (v * kickSound.vol) t
    W.expRamp (W.param "gain" gn) silence (t + kickSound.decay)
    W.connect o gn
    W.connect gn g.out
    W.start o t
    W.stop o (t + kickSound.length)
  else do
    nb <- noiseBuffer g
    let
      sn = ty == Snare
      hit = if sn then snareNoise else hatNoise
    src <- W.createBufferSource g.ac
    f <- W.createBiquadFilter g.ac
    gn <- W.createGain g.ac
    W.setBuffer src nb
    W.setType f "highpass"
    W.setValue (W.param "frequency" f) hit.cutoff
    W.setValueAtTime (W.param "gain" gn) (v * hit.vol) t
    W.expRamp (W.param "gain" gn) silence (t + hit.decay)
    W.connect src f
    W.connect f gn
    W.connect gn g.out
    W.start src t
    W.stop src (t + hit.decay + stopTail)
    when sn do
      o <- W.createOscillator g.ac
      g2 <- W.createGain g.ac
      W.setType o "triangle"
      W.setValue (W.param "frequency" o) snareBody.hz
      W.setValueAtTime (W.param "gain" g2) (v * snareBody.vol) t
      W.expRamp (W.param "gain" g2) silence (t + snareBody.decay)
      W.connect o g2
      W.connect g2 g.out
      W.start o t
      W.stop o (t + snareBody.length)

-- ---- the instruments' files ----

-- The first time an instrument is asked for, its script `sounds/<name>.js` is added to the
-- page. The script puts an object { midi note: base64 mp3 } into `window.JELLY_SF[name]` (a
-- "soundfont", a few notes per instrument). Each mp3 is decoded to bytes (`decodeBase64`) and
-- then to audio by the browser.

-- | Where the soundfont scripts are, and the global object they add their notes to.
soundDir :: String
soundDir = "sounds/"

soundFontGlobal :: String
soundFontGlobal = "JELLY_SF"

-- | Add a script tag and wait until it has loaded (or failed).
loadScript :: String -> Aff Unit
loadScript src = makeAff \cb -> do
  doc <- window >>= document
  el <- createElement "script" (toDocument doc)
  setAttribute "src" src el
  let tgt = El.toEventTarget el
  ok <- eventListener \_ -> cb (Right unit)
  bad <- eventListener \_ -> cb (Left (error ("cannot load " <> src)))
  addEventListener (EventType "load") ok false tgt
  addEventListener (EventType "error") bad false tgt
  mh <- head doc
  for_ mh \h -> appendChild (El.toNode el) (HE.toNode h)
  pure nonCanceler

-- | window.JELLY_SF[name], an object of midi note -> base64 mp3
soundFont :: String -> Effect (Maybe Foreign)
soundFont name = do
  w <- window
  pure $ either (const Nothing) Just $ runExcept do
    sf <- readProp soundFontGlobal (unsafeToForeign w)
    readProp name sf >>= \o -> keys o $> o

-- | Fetch (once) and decode every note of the named instrument.
fetchInst :: W.AudioContext -> String -> Aff Inst
fetchInst ac name = do
  have <- liftEffect (soundFont name)
  when (not (isJust have)) (loadScript (soundDir <> name <> ".js"))
  raw <- liftEffect (soundFont name >>= maybe (Ex.throwException (error ("no samples for " <> name))) pure)
  ks <- either (const (pure [])) pure (runExcept (keys raw))
  pairs <- for ks \k -> do
    txt <- either (const (pure "")) pure (runExcept (readProp k raw >>= readString))
    bytes <- liftEffect (decodeBase64 txt)
    buf <- toAffE (W.decodeAudioData ac bytes)
    pure (Tuple (fromMaybe 0 (fromString k)) buf)
  pure { notes: sort (map fst pairs), buf: Map.fromFoldable pairs }

-- | The value (0-63) of a base64 character code; -1 for anything else (padding, newlines).
b64Value :: Int -> Int
b64Value c
  | c >= 65 && c <= 90 = c - 65
  | c >= 97 && c <= 122 = c - 71
  | c >= 48 && c <= 57 = c + 4
  | c == 43 = 62
  | c == 47 = 63
  | otherwise = -1

-- | Decode base64 text into bytes: every 4 characters carry 3 bytes (6 bits each).
-- | Done by hand because the page's own decoder would need a string round trip per note.
base64Bytes :: String -> Array Int
base64Bytes str = STA.run do
  out <- STA.new
  let codes = map toCharCode (toCharArray str)
  let len = length codes
  ST.for 0 ((len + 3) / 4) \j -> do
    let
      i = j * 4
      at k = fromMaybe (-1) (map b64Value (codes !! (i + k)))
      a = at 0
      b = at 1
      c = at 2
      d = at 3
    when (a >= 0 && b >= 0) do
      void $ STA.push (((a * 4) + (b / 16)) `mod` 256) out
      when (c >= 0) do
        void $ STA.push (((b `mod` 16) * 16 + c / 4) `mod` 256) out
        when (d >= 0) $ void $ STA.push (((c `mod` 4) * 64 + d) `mod` 256) out
  pure out

-- | Decode base64 text into a buffer of bytes.
decodeBase64 :: String -> Effect ArrayBuffer
decodeBase64 str = do
  u8 :: Uint8Array <- TA.fromArray (map UInt.fromInt (base64Bytes str))
  pure (TA.buffer u8)
