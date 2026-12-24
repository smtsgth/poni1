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
-- |   * `note`: a sample of a real instrument (loaded by `loadInsts`, see `Sound.Font`),
-- |     moved to the wanted pitch by changing its playback rate.
-- |   * `drum`: a kick (a sine falling in pitch), a snare (noise plus a triangle) or a
-- |     hat (high-passed noise), made on the spot.
module Jelly.Sound
  ( init
  , ready
  , now
  , suspend
  , resume
  , setVolume
  , setSfxVolume
  , Wave(..)
  , Beep
  , beep
  , loadInsts
  , note
  , Drum(..)
  , drum
  ) where

import Prelude

import Data.Array (foldl, replicate, (!!))
import Data.ArrayBuffer.Typed as TA
import Data.ArrayBuffer.Types (Float32Array)
import Data.Either (either)
import Data.Float32 as F32
import Data.Foldable (for_)
import Data.Int (floor, toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Number (abs, pow)
import Data.Traversable (for, traverse)
import Effect (Effect)
import Effect.Aff (Aff, Fiber, joinFiber, launchAff, launchAff_, try)
import Effect.Class (liftEffect)
import Effect.Exception as Ex
import Effect.Random (random)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import FFI.WebAudio as W
import Jelly.Config (defaultSfxVolume, defaultVolume)
import Jelly.Sound.Font (Inst, instrument)
import Jelly.Sound.Font as Font

-- | The Web Audio objects: the context, the effects bus and the music bus.
type Graph = { ac :: W.AudioContext, sfx :: W.Node, out :: W.Node }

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

-- | The music bus's compressor: above the threshold (dB), the loudness rises `ratio` times less.
compThreshold :: Number
compThreshold = -16.0

compRatio :: Number
compRatio = 4.0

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

data Wave = Sine | Triangle | Square

waveName :: Wave -> String
waveName = case _ of
  Sine -> "sine"
  Triangle -> "triangle"
  Square -> "square"

-- | A short effect: pitch (Hz), length (s), wave shape, loudness (0-1) and a pitch slide
-- | (the pitch glides to `hz` x `slide` over the length; 0 = none).
type Beep = { hz :: Number, sec :: Number, wave :: Wave, vol :: Number, slide :: Number }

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
  inst <- Font.load g.ac name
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

-- | The kick: a sine falling from `from` to `to` Hz over `sweep` s, fading over `decay` s.
kickSound :: { from :: Number, to :: Number, sweep :: Number, vol :: Number, decay :: Number, length :: Number }
kickSound = { from: 140.0, to: 42.0, sweep: 0.13, vol: 0.9, decay: 0.3, length: 0.32 }

-- | The snare and hat are high-passed noise (`cutoff` Hz) fading over `decay` s.
type NoiseHit = { decay :: Number, cutoff :: Number, vol :: Number }

snareNoise :: NoiseHit
snareNoise = { decay: 0.16, cutoff: 1200.0, vol: 0.4 }

hatNoise :: NoiseHit
hatNoise = { decay: 0.045, cutoff: 7000.0, vol: 0.13 }

-- | The body of the snare: a short triangle tone under the noise.
snareBody :: { hz :: Number, vol :: Number, decay :: Number, length :: Number }
snareBody = { hz: 190.0, vol: 0.25, decay: 0.08, length: 0.1 }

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
