-- | Sampled instruments: soundfont scripts in `sounds/`, decoded note by note.
module Jelly.Sound.Font (Inst, load) where

import Prelude

import Control.Monad.Except (runExcept)
import Data.Array (sort)
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Int (fromString)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Effect.Exception (error)
import Effect.Exception as Ex
import FFI.WebAudio as W
import Foreign (Foreign, readString, unsafeToForeign)
import Foreign.Index (readProp)
import Foreign.Keys (keys)
import Jelly.Base64 as Base64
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

-- | Fetch (once) and decode every note of the named instrument.
load :: W.AudioContext -> String -> Aff Inst
load ac name = do
  have <- liftEffect (soundFont name)
  when (not (isJust have)) (loadScript ("sounds/" <> name <> ".js"))
  raw <- liftEffect (soundFont name) >>= maybe' (error ("no samples for " <> name))
  ks <- either (const (pure [])) pure (runExcept (keys raw))
  pairs <- for ks \k -> do
    txt <- either (const (pure "")) pure (runExcept (readProp k raw >>= readString))
    bytes <- liftEffect (Base64.decode txt)
    buf <- toAffE (W.decodeAudioData ac bytes)
    pure (Tuple (fromMaybe 0 (fromString k)) buf)
  pure { notes: sort (map (\(Tuple k _) -> k) pairs), buf: Map.fromFoldable pairs }
  where
  maybe' e = case _ of
    Just x -> pure x
    Nothing -> liftEffect (Ex.throwException e)
