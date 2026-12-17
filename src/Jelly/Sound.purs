-- | Sound effects, sampled instruments and synthesized drums on Web Audio.
module Jelly.Sound
  ( init
  , ready
  , now
  , suspend
  , resume
  , setVolume
  , Wave(..)
  , tone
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
import Data.Either (Either(..), either)
import Data.Float32 as F32
import Data.Foldable (for_)
import Data.Int (floor, fromString, toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (abs, pow)
import Data.String.CodeUnits (toCharArray)
import Data.Char (toCharCode)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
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

type Graph = { ac :: W.AudioContext, sfx :: W.Node, out :: W.Node }

type Inst = { notes :: Array Int, buf :: Map Int W.Buffer }

type State =
  { graph :: Maybe Graph
  , vol :: Number
  , noise :: Maybe W.Buffer
  , insts :: Map String Inst
  , loading :: Map String (Fiber Unit)
  }

state :: Ref State
state = unsafePerformEffect $ Ref.new
  { graph: Nothing, vol: 0.6, noise: Nothing, insts: Map.empty, loading: Map.empty }

-- | Release time (seconds) and loudness of each instrument.
instrument :: String -> { rel :: Number, lv :: Number }
instrument = case _ of
  "marimba" -> { rel: 0.15, lv: 0.9 }
  "glockenspiel" -> { rel: 0.5, lv: 0.35 }
  "flute" -> { rel: 0.12, lv: 0.75 }
  "vibraphone" -> { rel: 0.6, lv: 0.7 }
  "music_box" -> { rel: 0.6, lv: 0.55 }
  "steel_drums" -> { rel: 0.25, lv: 0.75 }
  "trumpet" -> { rel: 0.1, lv: 0.55 }
  "pizzicato_strings" -> { rel: 0.12, lv: 0.6 }
  "electric_piano_1" -> { rel: 0.35, lv: 0.5 }
  "acoustic_guitar_nylon" -> { rel: 0.3, lv: 0.6 }
  "string_ensemble_1" -> { rel: 0.5, lv: 0.3 }
  "acoustic_bass" -> { rel: 0.08, lv: 1.0 }
  "slap_bass_1" -> { rel: 0.06, lv: 0.75 }
  _ -> { rel: 0.15, lv: 1.0 }

withGraph :: (Graph -> Effect Unit) -> Effect Unit
withGraph f = Ref.read state >>= \s -> for_ s.graph f

quiet :: Effect Unit -> Effect Unit
quiet e = void (Ex.try e)

-- ---- context ----

init :: Effect Unit
init = quiet do
  s <- Ref.read state
  g <- case s.graph of
    Just g -> pure g
    Nothing -> do
      ac <- W.newContext
      sfx <- W.createGain ac
      W.connect sfx (W.destination ac)
      out <- W.createGain ac
      W.setValue (W.param "gain" out) s.vol
      comp <- W.createCompressor ac
      W.setValue (W.param "threshold" comp) (-16.0)
      W.setValue (W.param "ratio" comp) 4.0
      W.connect out comp
      W.connect comp (W.destination ac)
      let g = { ac, sfx, out }
      Ref.modify_ (_ { graph = Just g }) state
      pure g
  W.resumeCtx g.ac

ready :: Effect Boolean
ready = isJust <<< _.graph <$> Ref.read state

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

-- ---- sound effects ----

data Wave = Sine | Triangle | Square

waveName :: Wave -> String
waveName = case _ of
  Sine -> "sine"
  Triangle -> "triangle"
  Square -> "square"

-- | frequency, duration, wave shape, volume, pitch slide factor (0 = none)
tone :: Number -> Number -> Wave -> Number -> Number -> Effect Unit
tone f d ty v slide = withGraph \g -> do
  o <- W.createOscillator g.ac
  gn <- W.createGain g.ac
  t <- W.currentTime g.ac
  W.setType o (waveName ty)
  W.setValueAtTime (W.param "frequency" o) f t
  when (slide > 0.0) $ W.expRamp (W.param "frequency" o) (f * slide) (t + d)
  W.setValueAtTime (W.param "gain" gn) v t
  W.expRamp (W.param "gain" gn) 0.001 (t + d)
  W.connect o gn
  W.connect gn g.sfx
  W.start o t
  W.stop o (t + d + 0.02)

-- ---- sampled instruments ----

b64Value :: Int -> Int
b64Value c
  | c >= 65 && c <= 90 = c - 65
  | c >= 97 && c <= 122 = c - 71
  | c >= 48 && c <= 57 = c + 4
  | c == 43 = 62
  | c == 47 = 63
  | otherwise = -1

-- | Decode base64 text into bytes.
base64 :: String -> Array Int
base64 str = STA.run do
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

toArrayBuffer :: Array Int -> Effect ArrayBuffer
toArrayBuffer bytes = do
  u8 :: Uint8Array <- TA.fromArray (map UInt.fromInt bytes)
  pure (TA.buffer u8)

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
    sf <- readProp "JELLY_SF" (unsafeToForeign w)
    readProp name sf >>= \o -> keys o $> o

loadInst :: Graph -> String -> Aff Unit
loadInst g name = do
  have <- liftEffect (soundFont name)
  when (not (isJust have)) (loadScript ("sounds/" <> name <> ".js"))
  raw <- liftEffect (soundFont name) >>= maybe' (error ("no samples for " <> name))
  ks <- either (const (pure [])) pure (runExcept (keys raw))
  pairs <- for ks \k -> do
    txt <- either (const (pure "")) pure (runExcept (readProp k raw >>= readString))
    bytes <- liftEffect (toArrayBuffer (base64 txt))
    buf <- toAffE (W.decodeAudioData g.ac bytes)
    pure (Tuple (fromMaybe 0 (fromString k)) buf)
  let inst = { notes: sort (map (\(Tuple k _) -> k) pairs), buf: Map.fromFoldable pairs }
  liftEffect $ Ref.modify_ (\s -> s { insts = Map.insert name inst s.insts }) state
  where
  maybe' e = case _ of
    Just x -> pure x
    Nothing -> liftEffect (Ex.throwException e)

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

-- | instrument, midi note, start time, duration, velocity, pan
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
          W.setValue (W.param "playbackRate" src) (pow 2.0 (toNumber (m - base) / 12.0))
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
          W.stop src (t + dur + rel + 0.05)
    _, _ -> pure unit

-- ---- drums ----

noiseBuffer :: Graph -> Effect W.Buffer
noiseBuffer g = do
  s <- Ref.read state
  case s.noise of
    Just b -> pure b
    Nothing -> do
      let len = floor (W.sampleRate g.ac * 0.4)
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
    W.setValueAtTime (W.param "frequency" o) 140.0 t
    W.expRamp (W.param "frequency" o) 42.0 (t + 0.13)
    W.setValueAtTime (W.param "gain" gn) (v * 0.9) t
    W.expRamp (W.param "gain" gn) 0.001 (t + 0.3)
    W.connect o gn
    W.connect gn g.out
    W.start o t
    W.stop o (t + 0.32)
  else do
    nb <- noiseBuffer g
    let
      sn = ty == Snare
      d = if sn then 0.16 else 0.045
    src <- W.createBufferSource g.ac
    f <- W.createBiquadFilter g.ac
    gn <- W.createGain g.ac
    W.setBuffer src nb
    W.setType f "highpass"
    W.setValue (W.param "frequency" f) (if sn then 1200.0 else 7000.0)
    W.setValueAtTime (W.param "gain" gn) (v * (if sn then 0.4 else 0.13)) t
    W.expRamp (W.param "gain" gn) 0.001 (t + d)
    W.connect src f
    W.connect f gn
    W.connect gn g.out
    W.start src t
    W.stop src (t + d + 0.02)
    when sn do
      o <- W.createOscillator g.ac
      g2 <- W.createGain g.ac
      W.setType o "triangle"
      W.setValue (W.param "frequency" o) 190.0
      W.setValueAtTime (W.param "gain" g2) (v * 0.25) t
      W.expRamp (W.param "gain" g2) 0.001 (t + 0.08)
      W.connect o g2
      W.connect g2 g.out
      W.start o t
      W.stop o (t + 0.1)
