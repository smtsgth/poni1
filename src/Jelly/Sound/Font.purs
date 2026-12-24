-- | How an instrument gets loaded: the first time it is asked for, its script
-- | `sounds/<name>.js` is added to the page; the script puts an object `{ midi note:
-- | base64 mp3 }` into `window.JELLY_SF[name]` (a "soundfont", a few notes per
-- | instrument). Each mp3 is decoded to bytes (`decodeBase64`) and then to audio with the
-- | browser (`decodeAudioData`). Playing a note in between uses the nearest decoded one at
-- | a changed speed (see `Jelly.Sound.note`).
-- |
-- | Sampled instruments: soundfont scripts in `sounds/`, decoded note by note.
-- | Base64 text is decoded here too, as the soundfont scripts hold their notes in it.
module Jelly.Sound.Font (Inst, instrument, load) where

import Prelude

import Control.Monad.Except (runExcept)
import Control.Monad.ST as ST
import Data.Array (sort, length, (!!))
import Data.Array.ST as STA
import Data.ArrayBuffer.Typed as TA
import Data.ArrayBuffer.Types (ArrayBuffer, Uint8Array)
import Data.Char (toCharCode)
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Int (fromString)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String.CodeUnits (toCharArray)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Data.UInt as UInt
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Exception as Ex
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

-- | The decoded notes of one instrument, by midi note number.
type Inst = { notes :: Array Int, buf :: Map Int W.Buffer }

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
load :: W.AudioContext -> String -> Aff Inst
load ac name = do
  have <- liftEffect (soundFont name)
  when (not (isJust have)) (loadScript (soundDir <> name <> ".js"))
  raw <- liftEffect (soundFont name) >>= maybe' (error ("no samples for " <> name))
  ks <- either (const (pure [])) pure (runExcept (keys raw))
  pairs <- for ks \k -> do
    txt <- either (const (pure "")) pure (runExcept (readProp k raw >>= readString))
    bytes <- liftEffect (decodeBase64 txt)
    buf <- toAffE (W.decodeAudioData ac bytes)
    pure (Tuple (fromMaybe 0 (fromString k)) buf)
  pure { notes: sort (map (\(Tuple k _) -> k) pairs), buf: Map.fromFoldable pairs }
  where
  maybe' e = case _ of
    Just x -> pure x
    Nothing -> liftEffect (Ex.throwException e)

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

-- ---- base64 ----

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
