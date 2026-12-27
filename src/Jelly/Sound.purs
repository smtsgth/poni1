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
import Data.Array (foldl, replicate, sort, (!!))
import Data.ArrayBuffer.Typed as TA
import Data.ArrayBuffer.Types (Float32Array)
import Data.Either (Either(..), either)
import Data.Float32 as F32
import Data.Foldable (for_)
import Data.Int (floor, fromString, toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (abs, pow)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..), fst)
import Effect (Effect)
import Effect.Aff (Aff, Fiber, joinFiber, launchAff, launchAff_, makeAff, nonCanceler, try)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Exception as Ex
import Effect.Random (random)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import FFI.Loops (base64Bytes)
import FFI.WebAudio as W
import Foreign (Foreign, readString, unsafeToForeign)
import Foreign.Index (readProp)
import Foreign.Keys (keys)
import Jelly.Config (defaultSfxVolume, defaultVolume)
import Jelly.SoundMix (Beep, compRatio, compThreshold, hatNoise, instrument, kickSound, noiseFilter, noiseSeconds, releaseTail, silence, snareBody, snareNoise, stopTail)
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

-- | What the engine remembers: the graph once there is one, both volumes (also before there is),
-- | the noise, the instruments that are ready and those that are being fetched.
type State =
  { graph :: Maybe Graph
  , vol :: Number
  , sfxVol :: Number
  , noise :: Maybe W.Buffer
  , insts :: Map String Inst
  , loading :: Map String (Fiber Unit)
  }

-- | There is one engine for the whole page.
state :: Ref State
state = unsafePerformEffect $ Ref.new
  { graph: Nothing, vol: defaultVolume, sfxVol: defaultSfxVolume, noise: Nothing, insts: Map.empty, loading: Map.empty }

-- | How loud a gain is: what `W.createGain` makes.
volumeOf :: W.Node -> W.Param
volumeOf = W.param "gain"

-- | Do something with the graph, if `init` has made it.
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
      -- the effects go straight to the speakers, the music through a compressor
      sfx <- bus ac s.sfxVol
      W.connect sfx (W.destination ac)
      out <- bus ac s.vol
      comp <- W.createCompressor ac
      W.setValue (W.param "threshold" comp) compThreshold
      W.setValue (W.param "ratio" comp) compRatio
      W.connect out comp
      W.connect comp (W.destination ac)
      let g = { ac, sfx, out }
      Ref.modify_ (_ { graph = Just g }) state
      pure g
  -- (a browser may have put the engine to sleep)
  W.resumeCtx g.ac
  where
  bus ac loud = do
    gain <- W.createGain ac
    W.setValue (volumeOf gain) loud
    pure gain

-- | Whether `init` has run.
ready :: Effect Boolean
ready = isJust <<< _.graph <$> Ref.read state

-- | The audio clock in seconds (0 before `init`); notes are scheduled against it.
now :: Effect Number
now = Ref.read state >>= \s -> maybe (pure 0.0) (W.currentTime <<< _.ac) s.graph

-- | Hold all sound, the music too, while the game is paused.
suspend :: Effect Unit
suspend = quiet $ withGraph (W.suspendCtx <<< _.ac)

-- | Let it go on.
resume :: Effect Unit
resume = quiet $ withGraph (W.resumeCtx <<< _.ac)

-- | The loudness of the music.
setVolume :: Number -> Effect Unit
setVolume v = do
  Ref.modify_ (_ { vol = v }) state
  withGraph \g -> W.setValue (volumeOf g.out) v

-- | The loudness of the sound effects (the music has its own, `setVolume`).
setSfxVolume :: Number -> Effect Unit
setSfxVolume v = do
  Ref.modify_ (_ { sfxVol = v }) state
  withGraph \g -> W.setValue (volumeOf g.sfx) v

-- ---- sound effects ----

-- | Play a beep. The volume falls exponentially to nearly zero, so there is no click at
-- | the end.
beep :: Beep -> Effect Unit
beep { hz, sec, wave, vol, slide } = withGraph \g -> do
  t <- W.currentTime g.ac
  tone g g.sfx t
    { wave, hz, glide: if slide > 0.0 then Just { hz: hz * slide, sec } else Nothing, vol, decay: sec, length: sec + stopTail }

-- | A tone of an oscillator: its wave and pitch, the pitch it glides to (within `sec` seconds),
-- | its loudness, how soon that has faded (s) and when it is stopped.
type Tone = { wave :: String, hz :: Number, glide :: Maybe { hz :: Number, sec :: Number }, vol :: Number, decay :: Number, length :: Number }

-- | Play a tone at time `t` into a bus.
tone :: Graph -> W.Node -> Number -> Tone -> Effect Unit
tone g bus t x = do
  o <- W.createOscillator g.ac
  W.setType o x.wave
  W.setValueAtTime (W.param "frequency" o) x.hz t
  for_ x.glide \to -> W.expRamp (W.param "frequency" o) to.hz (t + to.sec)
  fading g bus t x.vol x.decay >>= W.connect o
  W.start o t
  W.stop o (t + x.length)

-- | A gain into a bus that falls from `vol` at time `t` to silence `decay` seconds later.
fading :: Graph -> W.Node -> Number -> Number -> Number -> Effect W.Node
fading g bus t vol decay = do
  gain <- W.createGain g.ac
  W.setValueAtTime (volumeOf gain) vol t
  W.expRamp (volumeOf gain) silence (t + decay)
  W.connect gain bus
  pure gain

-- ---- sampled instruments ----

-- | Fetch an instrument and keep it.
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
      -- fetch each instrument once: one that is on its way already is only waited for
      fibers <- for names \name -> do
        cur <- Ref.read state
        case Map.lookup name cur.loading of
          Just f -> pure f
          Nothing -> do
            f <- launchAff (loadInst g name)
            Ref.modify_ (\x -> x { loading = Map.insert name f x.loading }) state
            pure f
      -- wait for all of them, then say how it went
      launchAff_ do
        r <- try (traverse joinFiber fibers)
        liftEffect $ either (const bad) (const ok) r

-- | Twelve semitones double the pitch.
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
          -- the recorded note nearest to the one wanted, played faster or slower to reach it
          base = foldl (\b n -> if abs (toNumber (n - m)) < abs (toNumber (b - m)) then n else b) n0 inst.notes
        for_ (Map.lookup base inst.buf) \buf -> do
          src <- W.createBufferSource g.ac
          W.setBuffer src buf
          W.setValue (W.param "playbackRate" src) (pow 2.0 (toNumber (m - base) / semitonesPerOctave))
          gn <- W.createGain g.ac
          let
            { rel, lv: loud } = instrument name
            lv = vel * loud
          -- full loudness while it is held, then fading out
          W.setValueAtTime (volumeOf gn) lv t
          W.setValueAtTime (volumeOf gn) lv (t + dur)
          W.linearRamp (volumeOf gn) 0.0 (t + dur + rel)
          W.connect src gn
          -- (a note in the middle needs no panner)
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
      -- random samples from -1 to 1, made once and kept
      let len = floor (W.sampleRate g.ac * noiseSeconds)
      xs <- for (replicate len unit) \_ -> map (\r -> F32.fromNumber' (r * 2.0 - 1.0)) random
      data_ :: Float32Array <- TA.fromArray xs
      b <- W.createBuffer g.ac len
      W.copyToChannel b data_
      Ref.modify_ (_ { noise = Just b }) state
      pure b

-- | The three drums.
data Drum = Kick | Snare | Hat

-- | Play a drum at time t with volume v.
drum :: Drum -> Number -> Number -> Effect Unit
drum ty t v = withGraph \g -> case ty of
  Kick -> tone g g.out t
    { wave: kickSound.wave, hz: kickSound.from, glide: Just { hz: kickSound.to, sec: kickSound.sweep }, vol: v * kickSound.vol, decay: kickSound.decay, length: kickSound.length }
  Hat -> hiss g hatNoise
  Snare -> do
    hiss g snareNoise
    tone g g.out t { wave: snareBody.wave, hz: snareBody.hz, glide: Nothing, vol: v * snareBody.vol, decay: snareBody.decay, length: snareBody.length }
  where
  -- noise without its low part (`noiseFilter`)
  hiss g hit = do
    src <- W.createBufferSource g.ac
    f <- W.createBiquadFilter g.ac
    noiseBuffer g >>= W.setBuffer src
    W.setType f noiseFilter
    W.setValue (W.param "frequency" f) hit.cutoff
    W.connect src f
    fading g g.out t (v * hit.vol) hit.decay >>= W.connect f
    W.start src t
    W.stop src (t + hit.decay + stopTail)

-- ---- the instruments' files ----

-- The first time an instrument is asked for, its script `sounds/<name>.js` is added to the
-- page. The script puts an object { midi note: base64 mp3 } into `window.JELLY_SF[name]` (a
-- "soundfont", a few notes per instrument). Each mp3 is decoded to bytes (`base64Bytes`) and
-- then to audio by the browser.

-- | Where the soundfont scripts are, and the global object they add their notes to.
soundDir :: String
soundDir = "sounds/"

-- | That object's name.
soundFontGlobal :: String
soundFontGlobal = "JELLY_SF"

-- | Add a script tag and wait until it has loaded (or failed).
loadScript :: String -> Aff Unit
loadScript src = makeAff \cb -> do
  doc <- window >>= document
  el <- createElement "script" (toDocument doc)
  setAttribute "src" src el
  let tgt = El.toEventTarget el
  -- the task ends when the browser says that the script has run, or that it could not be had
  ok <- eventListener \_ -> cb (Right unit)
  bad <- eventListener \_ -> cb (Left (error ("cannot load " <> src)))
  addEventListener (EventType "load") ok false tgt
  addEventListener (EventType "error") bad false tgt
  -- putting it on the page starts the loading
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
  -- the file puts its notes in a global object; it is loaded unless that is there already
  have <- liftEffect (soundFont name)
  when (not (isJust have)) (loadScript (soundDir <> name <> ".js"))
  raw <- liftEffect (soundFont name >>= maybe (Ex.throwException (error ("no samples for " <> name))) pure)
  ks <- either (const (pure [])) pure (runExcept (keys raw))
  -- one recording for each note, by its number; decoding takes the browser a moment
  pairs <- for ks \k -> do
    txt <- either (const (pure "")) pure (runExcept (readProp k raw >>= readString))
    bytes <- liftEffect (base64Bytes txt)
    buf <- toAffE (W.decodeAudioData ac bytes)
    pure (Tuple (fromMaybe 0 (fromString k)) buf)
  pure { notes: sort (map fst pairs), buf: Map.fromFoldable pairs }
