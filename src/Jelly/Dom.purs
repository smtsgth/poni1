-- | Page, input, timing and storage helpers built on the web-* libraries.
module Jelly.Dom
  ( module Web.DOM.Element
  , BoardView
  , Pad
  , byId
  , setText
  , clear
  , create
  , appendTo
  , setHidden
  , isHidden
  , setAttr
  , setStyle
  , getValue
  , setValue
  , setOptions
  , bodyClass
  , bodyAttr
  , onClick
  , onChange
  , onInput
  , makeBoard
  , windowSize
  , onResize
  , animate
  , every
  , after
  , storeGet
  , storeSet
  , onKeyDown
  , onKeyUp
  , onHold
  , onPointerDown
  , gamepad
  ) where

import Prelude

import Control.Monad.Except (runExcept)
import Data.Array ((!!))
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception (try)
import Effect.Now (now)
import Effect.Timer as Timer
import FFI.Browser as B
import Foreign (readBoolean, readNumber, unsafeToForeign)
import Foreign.Index (readProp, (!))
import Jelly.Gfx (CanvasEl)
import Unsafe.Coerce (unsafeCoerce)
import Web.DOM.DOMTokenList as DTL
import Web.DOM.Document (createElement)
import Web.DOM.Element (Element, classList, setAttribute, tagName, toEventTarget, toNode)
import Web.DOM.Node (appendChild, setTextContent)
import Web.DOM.NonElementParentNode (getElementById)
import Web.Event.Event (Event, EventType(..), preventDefault, target)
import Web.Event.EventTarget (addEventListener, eventListener)
import Web.HTML (window)
import Web.HTML.HTMLDocument (body, toDocument, toNonElementParentNode)
import Web.HTML.HTMLElement as HE
import Web.HTML.HTMLInputElement as HI
import Web.HTML.HTMLSelectElement as HS
import Web.HTML.Window (document, innerHeight, innerWidth, localStorage, requestAnimationFrame)
import Web.HTML.Window as Win
import Web.Storage.Storage (getItem, setItem)
import Web.UIEvent.KeyboardEvent as KE

type BoardView =
  { root :: Element, cvEl :: Element, nxEl :: Element, cv :: CanvasEl, nx :: CanvasEl
  , sc :: Element, gar :: Element, ov :: Element, nm :: Element
  }

type Pad = { ok :: Boolean, l :: Boolean, r :: Boolean, d :: Boolean, h :: Boolean, rr :: Boolean, rl :: Boolean }

-- ---- elements ----

create :: String -> Array (Tuple String String) -> String -> Effect Element
create tag attrs txt = do
  doc <- window >>= document
  el <- createElement tag (toDocument doc)
  for_ attrs \(Tuple k v) -> setAttribute k v el
  when (txt /= "") $ setTextContent txt (toNode el)
  pure el

appendTo :: Element -> Element -> Effect Unit
appendTo parent child = void $ appendChild (toNode child) (toNode parent)

byId :: String -> Effect Element
byId id = do
  doc <- window >>= document
  m <- getElementById id (toNonElementParentNode doc)
  case m of
    Just el -> pure el
    Nothing -> create "div" [] "" -- detached stand-in, never shown

setText :: Element -> String -> Effect Unit
setText el s = setTextContent s (toNode el)

clear :: Element -> Effect Unit
clear el = setText el ""

setHidden :: Element -> Boolean -> Effect Unit
setHidden el h = for_ (HE.fromElement el) (HE.setHidden h)

isHidden :: Element -> Effect Boolean
isHidden el = maybe (pure true) HE.hidden (HE.fromElement el)

setAttr :: Element -> String -> String -> Effect Unit
setAttr el k v = setAttribute k v el

setStyle :: Element -> String -> Effect Unit
setStyle el css = setAttribute "style" css el

getValue :: Element -> Effect String
getValue el = case HS.fromElement el, HI.fromElement el of
  Just s, _ -> HS.value s
  _, Just i -> HI.value i
  _, _ -> pure ""

setValue :: Element -> String -> Effect Unit
setValue el v = case HS.fromElement el, HI.fromElement el of
  Just s, _ -> HS.setValue v s
  _, Just i -> HI.setValue v i
  _, _ -> pure unit

setOptions :: Element -> Array { value :: String, label :: String } -> Effect Unit
setOptions sel opts = do
  clear sel
  for_ opts \o -> create "option" [ Tuple "value" o.value ] o.label >>= appendTo sel

withBody :: (Element -> Effect Unit) -> Effect Unit
withBody f = do
  doc <- window >>= document
  mb <- body doc
  for_ mb (f <<< HE.toElement)

bodyClass :: String -> Boolean -> Effect Unit
bodyClass cls flag = withBody \b -> classList b >>= \cl -> void (DTL.toggleForce cl cls flag)

bodyAttr :: String -> String -> Effect Unit
bodyAttr k v = withBody (setAttribute k v)

makeBoard :: Element -> Effect BoardView
makeBoard host = do
  root <- create "div" [ Tuple "class" "pl" ] ""
  ph <- create "div" [ Tuple "class" "ph" ] ""
  nm <- create "b" [ Tuple "class" "nm" ] ""
  sc <- create "span" [ Tuple "class" "sc" ] "0"
  gar <- create "div" [ Tuple "class" "gar" ] ""
  pb <- create "div" [ Tuple "class" "pb" ] ""
  well <- create "div" [ Tuple "class" "well" ] ""
  cvEl <- create "canvas" [ Tuple "class" "cv" ] ""
  ov <- create "div" [ Tuple "class" "bov", Tuple "hidden" "" ] ""
  nxEl <- create "canvas" [ Tuple "class" "nx" ] ""
  appendTo ph nm
  appendTo ph sc
  appendTo well cvEl
  appendTo well ov
  appendTo pb well
  appendTo pb nxEl
  appendTo root ph
  appendTo root gar
  appendTo root pb
  appendTo host root
  pure { root, cvEl, nxEl, cv: unsafeCoerce cvEl, nx: unsafeCoerce nxEl, sc, gar, ov, nm }

-- ---- events ----

on :: String -> Element -> (Event -> Effect Unit) -> Effect Unit
on ty el f = do
  l <- eventListener f
  addEventListener (EventType ty) l false (toEventTarget el)

onWindow :: String -> (Event -> Effect Unit) -> Effect Unit
onWindow ty f = do
  w <- window
  l <- eventListener f
  addEventListener (EventType ty) l false (Win.toEventTarget w)

onClick :: Element -> Effect Unit -> Effect Unit
onClick el f = on "click" el (const f)

onChange :: Element -> (String -> Effect Unit) -> Effect Unit
onChange el f = on "change" el \_ -> getValue el >>= f

onInput :: Element -> (String -> Effect Unit) -> Effect Unit
onInput el f = on "input" el \_ -> getValue el >>= f

onResize :: Effect Unit -> Effect Unit
onResize f = onWindow "resize" (const f)

typingInField :: Event -> Boolean
typingInField e = case target e of
  Just t -> let tg = tagName (unsafeCoerce t :: Element) in tg == "SELECT" || tg == "INPUT"
  Nothing -> false

onKeyDown :: (String -> Boolean -> Effect Boolean) -> Effect Unit
onKeyDown f = onWindow "keydown" \e -> case KE.fromEvent e of
  Just ke | not (typingInField e) -> do
    handled <- f (KE.code ke) (KE.repeat ke)
    when handled $ preventDefault e
  _ -> pure unit

onKeyUp :: (String -> Effect Unit) -> Effect Unit
onKeyUp f = onWindow "keyup" \e -> for_ (KE.fromEvent e) \ke -> f (KE.code ke)

onHold :: Element -> Effect Unit -> Effect Unit -> Effect Unit
onHold el down up = do
  on "pointerdown" el \e -> preventDefault e *> down
  for_ [ "pointerup", "pointerleave", "pointercancel" ] \ty -> on ty el (const up)

onPointerDown :: Element -> Effect Boolean -> Effect Unit
onPointerDown el f = on "pointerdown" el \e -> f >>= \b -> when b (preventDefault e)

-- ---- window, timing, storage ----

windowSize :: Effect { w :: Number, h :: Number, dpr :: Number }
windowSize = do
  win <- window
  w <- innerWidth win
  h <- innerHeight win
  let dpr = either (const 1.0) identity (runExcept (readProp "devicePixelRatio" (unsafeToForeign win) >>= readNumber))
  pure { w: toN w, h: toN h, dpr: min 2.0 (max 1.0 dpr) }
  where
  toN = unsafeCoerce :: Int -> Number

animate :: (Number -> Effect Unit) -> Effect Unit
animate f = loop
  where
  loop = do
    t <- now
    f (unwrap (unInstant t))
    void (window >>= requestAnimationFrame loop)

every :: Int -> Effect Unit -> Effect Unit
every ms f = void (Timer.setInterval ms f)

after :: Int -> Effect Unit -> Effect Unit
after ms f = void (Timer.setTimeout ms f)

storeGet :: String -> String -> Effect String
storeGet k d = do
  r <- try (window >>= localStorage >>= getItem k)
  pure case r of
    Right (Just v) -> v
    _ -> d

storeSet :: String -> String -> Effect Unit
storeSet k v = void $ try (window >>= localStorage >>= setItem k v)

-- ---- game controllers ----

gamepad :: Int -> Effect Pad
gamepad i = do
  pads <- B.gamepads
  pure case pads !! i of
    Nothing -> none
    Just p -> either (const none) identity (runExcept (readPad p))
  where
  none = { ok: false, l: false, r: false, d: false, h: false, rr: false, rl: false }
  readPad p = do
    buttons <- p ! "buttons"
    axes <- p ! "axes"
    let
      bt k = either (const false) identity (runExcept (buttons ! k >>= readProp "pressed" >>= readBoolean))
      ax k = either (const 0.0) identity (runExcept (axes ! k >>= readNumber))
    pure
      { ok: true
      , l: bt 14 || ax 0 < -0.5
      , r: bt 15 || ax 0 > 0.5
      , d: bt 13 || ax 1 > 0.5
      , h: bt 12 || bt 3
      , rr: bt 0
      , rl: bt 1 || bt 2
      }

