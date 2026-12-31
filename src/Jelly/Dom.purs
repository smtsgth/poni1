-- | Page, input, timing and storage helpers built on the web-* libraries.
-- |
-- | Everything that touches the browser page goes through here, so the rest of the game
-- | never calls the web libraries directly. The groups are: finding and changing elements
-- | (`byId`, `setText`, ...; `setTextId` and its like do both at once), events (`onClickId`,
-- | `onKeyDown`, `onHold`, `onPointerDown`), the gamepad (`gamepad`, read as a `Pad`), timing
-- | (`animate` for the frame loop, `every`, `after`, `nowMs`) and the browser's local
-- | storage (`storeGet` with a default, `storeSet`). Anything the browser may refuse (storage
-- | in private mode, say) is caught, so the game keeps running.
module Jelly.Dom
  -- elements
  ( module Exports
  , byId, create, addNew, appendTo, addToHead, clear, setText, setAttr, setDisabled, onClick, setStyle, setHidden, isHidden
  , setValue, getValue, setOptions, stepSelect
  , setPressed, setTextId, setHiddenId, setPressedId
  , bodyClass, bodyAttr
  -- events
  , on, onClickId, onChange, onInput, onKeyDown, onKeyUp, onHold, onPointerDown, onResize, onWindow, onPoint, onPress, onHeldSlider, onAnyInput, onWheel
  -- window, timing, storage
  , windowSize, bounds, cssNumber, animate, nowMs, every, after
  , storeGet, storeSet, storeRemove, storeKeys, adoptStore, flagText, isFlagOn, readOr
  -- game controllers
  , Pad, padIdle, gamepad
  ) where

import Prelude

import Control.Monad.Except (runExcept)
import Data.Array (mapMaybe, range, zip, (!!))
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..), either, isLeft)
import Data.Foldable (any, for_, traverse_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Newtype (unwrap)
import Data.String (Pattern(..), stripPrefix)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception (try)
import Effect.Now (now)
import Effect.Timer as Timer
import FFI.Browser as B
import Foreign (F, readBoolean, readNumber, readString, unsafeToForeign)
import Foreign.Index (readProp, (!))
import Jelly.Keys (padControls, stickAxis, stickThreshold, wheelLine)
import Jelly.Look (dprRange)
import Web.DOM.DOMTokenList as DTL
import Web.DOM.Document (createElement)
import Web.DOM.Element (Element) as Exports
import Web.DOM.Element (Element, classList, getAttribute, setAttribute, tagName, toEventTarget, toNode, toParentNode)
import Web.DOM.Element as El
import Web.DOM.HTMLCollection (toArray)
import Web.DOM.Node (appendChild, setTextContent, textContent)
import Web.DOM.NonElementParentNode (getElementById)
import Web.DOM.ParentNode (children)
import Web.Event.Event (Event, EventType(..), preventDefault, target)
import Web.Event.EventTarget (EventTarget, addEventListener, eventListener)
import Web.HTML (window)
import Web.HTML.HTMLDocument (body, head, toDocument, toNonElementParentNode)
import Web.HTML.HTMLElement as HE
import Web.HTML.HTMLButtonElement as HB
import Web.HTML.HTMLInputElement as HI
import Web.HTML.HTMLSelectElement as HS
import Web.HTML.Window (document, innerHeight, innerWidth, localStorage, requestAnimationFrame)
import Web.HTML.Window as Win
import Web.Storage.Storage (getItem, key, removeItem, setItem)
import Web.Storage.Storage as Storage
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.MouseEvent as ME
import Web.UIEvent.WheelEvent as WE

-- | One controller read once: `ok` is false when none is connected; the rest say whether each
-- | button is held (left, right, down, hard drop, turn right, turn left). Sticks count as the
-- | pad directions too.
type Pad = { ok :: Boolean, l :: Boolean, r :: Boolean, d :: Boolean, h :: Boolean, rr :: Boolean, rl :: Boolean }

-- ---- elements ----

-- | Make a page element of the given tag with attributes and text (not yet on the page: `addNew`
-- | makes one in its place, `appendTo` puts one there).
create :: String -> Array (Tuple String String) -> String -> Effect Element
create tag attrs txt = do
  doc <- window >>= document
  el <- createElement tag (toDocument doc)
  for_ attrs \(Tuple k v) -> setAttribute k v el
  when (txt /= "") $ setTextContent txt (toNode el)
  pure el

-- | Make such an element as the last one inside `parent`.
addNew :: Element -> String -> Array (Tuple String String) -> String -> Effect Element
addNew parent tag attrs txt = do
  el <- create tag attrs txt
  appendTo parent el
  pure el

-- | Put `child` at the end of `parent`.
appendTo :: Element -> Element -> Effect Unit
appendTo parent child = void $ appendChild (toNode child) (toNode parent)

-- | Put an element into the page's head, as a script that is to be loaded.
addToHead :: Element -> Effect Unit
addToHead el = window >>= document >>= head >>= traverse_ \h -> appendTo (HE.toElement h) el

-- | The element with this id. A missing one gives a detached stand-in, so a typo never crashes the
-- | game.
byId :: String -> Effect Element
byId id = do
  doc <- window >>= document
  m <- getElementById id (toNonElementParentNode doc)
  case m of
    Just el -> pure el
    Nothing -> create "div" [] "" -- detached stand-in, never shown

-- | Replace everything in the element by this plain text.
setText :: Element -> String -> Effect Unit
setText el s = setTextContent s (toNode el)

-- | Empty the element.
clear :: Element -> Effect Unit
clear el = setText el ""

-- | Show or hide an element (the `hidden` attribute).
setHidden :: Element -> Boolean -> Effect Unit
setHidden el h = for_ (HE.fromElement el) (HE.setHidden h)

-- | Whether the element is hidden (true for an element that cannot be hidden).
isHidden :: Element -> Effect Boolean
isHidden el = maybe (pure true) HE.hidden (HE.fromElement el)

-- | Set an attribute.
setAttr :: Element -> String -> String -> Effect Unit
setAttr el k v = setAttribute k v el

-- | Replace the element's inline CSS with this text.
setStyle :: Element -> String -> Effect Unit
setStyle el css = setAttribute "style" css el

-- | The value of a select box or input; empty for anything else.
getValue :: Element -> Effect String
getValue el = case HS.fromElement el, HI.fromElement el of
  Just s, _ -> HS.value s
  _, Just i -> HI.value i
  _, _ -> pure ""

-- | Set the value of a select box or input.
setValue :: Element -> String -> Effect Unit
setValue el v = case HS.fromElement el, HI.fromElement el of
  Just s, _ -> HS.setValue v s
  _, Just i -> HI.setValue v i
  _, _ -> pure unit

-- | Replace the choices of a select box. If only what they are called has changed, they stay and
-- | get their new words, so that a menu that is open is not disturbed.
setOptions :: Element -> Array { value :: String, label :: String } -> Effect Unit
setOptions sel opts = do
  old <- children (toParentNode sel) >>= toArray
  values <- traverse (getAttribute "value") old
  if values == map (Just <<< _.value) opts then for_ (zip old opts) \(Tuple el o) -> do
    words <- textContent (toNode el)
    when (words /= o.label) (setText el o.label)
  else do
    clear sel
    for_ opts \o -> addNew sel "option" [ Tuple "value" o.value ] o.label

-- | Move a select box on by some items (back if negative), but not past its ends. Whether it moved.
stepSelect :: Element -> Int -> Effect Boolean
stepSelect el by = case HS.fromElement el of
  Nothing -> pure false
  Just sel -> do
    n <- HS.length sel
    i <- HS.selectedIndex sel
    let to = max 0 (min (n - 1) (i + by))
    HS.setSelectedIndex to sel
    pure (to /= i)

-- | Whether a button looks pressed.
setPressed :: Element -> Boolean -> Effect Unit
setPressed el p = setAttr el "aria-pressed" (show p)

-- | Grey an input or a button out, or let it be used again.
setDisabled :: Element -> Boolean -> Effect Unit
setDisabled el off = do
  for_ (HI.fromElement el) (HI.setDisabled off)
  for_ (HB.fromElement el) (HB.setDisabled off)

-- | Set the text of the element with this id.
setTextId :: String -> String -> Effect Unit
setTextId id s = byId id >>= \el -> setText el s

-- | Hide or show the element with this id.
setHiddenId :: String -> Boolean -> Effect Unit
setHiddenId id h = byId id >>= \el -> setHidden el h

-- | Mark the button with this id as chosen or not.
setPressedId :: String -> Boolean -> Effect Unit
setPressedId id p = byId id >>= \el -> setPressed el p

-- | Run an action on the body element, if the page has one.
withBody :: (Element -> Effect Unit) -> Effect Unit
withBody f = do
  doc <- window >>= document
  mb <- body doc
  for_ mb (f <<< HE.toElement)

-- | Turn a class of the body on or off.
bodyClass :: String -> Boolean -> Effect Unit
bodyClass cls flag = withBody \b -> classList b >>= \cl -> void (DTL.toggleForce cl cls flag)

-- | Set an attribute of the body.
bodyAttr :: String -> String -> Effect Unit
bodyAttr k v = withBody (setAttribute k v)

-- ---- events ----

-- | Listen for an event of this type on an element.
on :: String -> Element -> (Event -> Effect Unit) -> Effect Unit
on ty el = listen false (toEventTarget el) ty

-- | Listen for an event of this type; `early` is before what lies inside the target hears of it.
listen :: Boolean -> EventTarget -> String -> (Event -> Effect Unit) -> Effect Unit
listen early target' ty f = do
  l <- eventListener f
  addEventListener (EventType ty) l early target'

-- | Run an action when the wheel turns over an element, with how far (CSS pixels, down is
-- | positive); the page then does not scroll. With Ctrl held the wheel zooms the page as ever.
onWheel :: Element -> (Number -> Effect Unit) -> Effect Unit
onWheel el f = on "wheel" el \e -> for_ (WE.fromEvent e) \we -> unless (ME.ctrlKey (WE.toMouseEvent we)) do
  preventDefault e
  f (B.wheelPixels wheelLine we)

-- | Listen for an event of this type on the whole window.
onWindow :: String -> (Event -> Effect Unit) -> Effect Unit
onWindow ty f = window >>= \w -> listen false (Win.toEventTarget w) ty f

-- | Run an action when the element is clicked.
onClick :: Element -> Effect Unit -> Effect Unit
onClick el f = on "click" el (const f)

-- | Run an action when the element with this id is clicked.
onClickId :: String -> Effect Unit -> Effect Unit
onClickId id f = byId id >>= \el -> onClick el f

-- | Run an action with the new value when a select box or input is changed and let go.
onChange :: Element -> (String -> Effect Unit) -> Effect Unit
onChange el f = on "change" el \_ -> getValue el >>= f

-- | Run an action with the value on every change while it is being moved (for sliders).
onInput :: Element -> (String -> Effect Unit) -> Effect Unit
onInput el f = on "input" el \_ -> getValue el >>= f

-- | Run an action when the window changes size.
onResize :: Effect Unit -> Effect Unit
onResize f = onWindow "resize" (const f)

-- | Run `enter` when the element is pointed at, reached with the keyboard or pressed, and
-- | `leave` when that ends.
onPoint :: Element -> Effect Unit -> Effect Unit -> Effect Unit
onPoint el enter leave = do
  for_ [ "focus", "click" ] \ty -> on ty el (const enter)
  on "blur" el (const leave)
  -- a finger "leaves" as soon as it is lifted, so only the mouse counts here
  on "pointerenter" el \e -> when (byMouse e) enter
  on "pointerleave" el \e -> when (byMouse e) leave

-- | Run `enter` when a button in the element is pressed, and `leave` when the mouse or the
-- | keyboard then goes elsewhere.
onPress :: Element -> Effect Unit -> Effect Unit -> Effect Unit
onPress el enter leave = do
  onClick el enter
  on "focusout" el (const leave)
  on "pointerleave" el \e -> when (byMouse e) leave

-- | Run `enter` when a slider is taken hold of and whenever it moves, and `leave` when it is let
-- | go.
onHeldSlider :: Element -> Effect Unit -> Effect Unit -> Effect Unit
onHeldSlider el enter leave = do
  for_ [ "pointerdown", "input" ] \ty -> on ty el (const enter)
  for_ [ "pointerup", "pointercancel", "blur" ] \ty -> on ty el (const leave)

-- | Whether the event is one of the mouse (not of a finger or a pen).
byMouse :: Event -> Boolean
byMouse e = readOr "" (readProp "pointerType" (unsafeToForeign e) >>= readString) == "mouse"

-- | What was read from a value of the browser's, or this when it is not there or of another kind.
readOr :: forall a. a -> F a -> a
readOr other = either (const other) identity <<< runExcept

-- | Run an action whenever a key, a button or the wheel is used anywhere, or the window changes
-- | size. It runs before what the element under it does.
onAnyInput :: Effect Unit -> Effect Unit
onAnyInput f = do
  w <- window
  for_ [ "pointerdown", "keydown", "wheel", "resize" ] \ty -> listen true (Win.toEventTarget w) ty (const f)

-- | Whether the event comes from a select box or input, where keys belong to the field and not to
-- | the game.
typingInField :: Event -> Boolean
typingInField e = maybe false (\el -> tagName el == "SELECT" || tagName el == "INPUT") (target e >>= El.fromEventTarget)

-- | Run an action with the key code and whether it is a repeat; if it returns true, the
-- | browser's own use of the key (scrolling and so on) is stopped. Keys typed in a field are
-- | ignored.
onKeyDown :: (String -> Boolean -> Effect Boolean) -> Effect Unit
onKeyDown f = onWindow "keydown" \e -> case KE.fromEvent e of
  Just ke | not (typingInField e) -> do
    handled <- f (KE.code ke) (KE.repeat ke)
    when handled $ preventDefault e
  _ -> pure unit

-- | Run an action with the key code when a key is let go.
onKeyUp :: (String -> Effect Unit) -> Effect Unit
onKeyUp f = onWindow "keyup" \e -> for_ (KE.fromEvent e) \ke -> f (KE.code ke)

-- | Run `down` when the element is pressed and `up` when the press ends (let go, left the element or
-- | cancelled); used for touch buttons.
onHold :: Element -> Effect Unit -> Effect Unit -> Effect Unit
onHold el down up = do
  on "pointerdown" el \e -> preventDefault e *> down
  for_ [ "pointerup", "pointerleave", "pointercancel" ] \ty -> on ty el (const up)

-- | Run an action when the element is pressed; if it returns true the browser's own handling (such
-- | as scrolling on touch) is stopped.
onPointerDown :: Element -> Effect Boolean -> Effect Unit
onPointerDown el f = on "pointerdown" el \e -> f >>= \b -> when b (preventDefault e)

-- ---- window, timing, storage ----

-- | The window's size in CSS pixels and its pixel ratio (kept within `Look.dprRange`).
windowSize :: Effect { w :: Number, h :: Number, dpr :: Number }
windowSize = do
  win <- window
  w <- innerWidth win
  h <- innerHeight win
  let dpr = readOr dprRange.min (readProp "devicePixelRatio" (unsafeToForeign win) >>= readNumber)
  pure { w: toNumber w, h: toNumber h, dpr: min dprRange.max (max dprRange.min dpr) }

-- | Where an element is in the window, and its size (CSS pixels).
bounds :: Element -> Effect { left :: Number, top :: Number, width :: Number, height :: Number }
bounds el = El.getBoundingClientRect el <#> \{ left, top, width, height } -> { left, top, width, height }

-- | A number that the page's stylesheet sets as a custom property, such as
-- | `--side-w: 176px` (0 when there is none).
cssNumber :: String -> Effect Number
cssNumber = B.cssNumber

-- | Call the action before every screen repaint with the time in ms, for ever.
animate :: (Number -> Effect Unit) -> Effect Unit
animate f = loop
  where
  loop = do
    t <- now
    f (unwrap (unInstant t))
    void (window >>= requestAnimationFrame loop)

-- | The clock, in milliseconds.
nowMs :: Effect Number
nowMs = (unwrap <<< unInstant) <$> now

-- | Run an action every `ms` milliseconds, for ever.
every :: Int -> Effect Unit -> Effect Unit
every ms f = void (Timer.setInterval ms f)

-- | Run an action once, `ms` milliseconds later.
after :: Int -> Effect Unit -> Effect Unit
after ms f = void (Timer.setTimeout ms f)

-- | What every name in the browser's storage begins with, as other pages of the same site share
-- | it. It says what kind of game this is and not what the game is called, which may change.
storePrefix :: String
storePrefix = "drop4-"

-- | What the names began with in earlier versions.
oldStorePrefix :: String
oldStorePrefix = "jelly-"

-- | Bring what earlier versions saved under their names to the names of now, one by one, so that
-- | no more room is needed than there was. What is there under a new name already is newer and
-- | stays; the old one is then left alone. To be done before anything is read.
adoptStore :: Effect Unit
adoptStore = void $ try do
  store <- window >>= localStorage
  n <- Storage.length store
  names <- traverse (_ `key` store) (range 0 (n - 1))
  for_ (mapMaybe (_ >>= stripPrefix (Pattern oldStorePrefix)) names) \name -> do
    let old = oldStorePrefix <> name
    text <- getItem old store
    there <- getItem (storePrefix <> name) store
    for_ text \t -> when (isNothing there) do
      removeItem old store
      done <- try (setItem (storePrefix <> name) t store)
      -- (if it cannot be written, nothing is lost)
      when (isLeft done) (setItem old t store)

-- | The saved text for a key, or the default when there is none or storage is not allowed.
storeGet :: String -> String -> Effect String
storeGet k d = do
  r <- try (window >>= localStorage >>= getItem (storePrefix <> k))
  pure case r of
    Right (Just v) -> v
    _ -> d

-- | A switch is saved as "1" (on) or "0".
flagText :: Boolean -> String
flagText b = if b then "1" else "0"

-- | Read such a switch back (anything but "1" is off).
isFlagOn :: String -> Boolean
isFlagOn = (_ == "1")

-- | Save text under a key; a failure (storage full or not allowed) is ignored.
storeSet :: String -> String -> Effect Unit
storeSet k v = void $ try (window >>= localStorage >>= setItem (storePrefix <> k) v)

-- | Forget what is saved under a key.
storeRemove :: String -> Effect Unit
storeRemove k = void $ try (window >>= localStorage >>= removeItem (storePrefix <> k))

-- | All the keys something is saved under.
storeKeys :: Effect (Array String)
storeKeys = either (const []) identity <$> try do
  store <- window >>= localStorage
  n <- Storage.length store
  names <- traverse (_ `key` store) (range 0 (n - 1))
  pure (mapMaybe (_ >>= stripPrefix (Pattern storePrefix)) names)

-- ---- game controllers ----

-- | A controller that is not plugged in: nothing is pressed.
padIdle :: Pad
padIdle = { ok: false, l: false, r: false, d: false, h: false, rr: false, rl: false }

-- | Read controller number `i` (`padIdle` when it is unplugged). Which button does what
-- | is set in `Jelly.Keys`.
gamepad :: Int -> Effect Pad
gamepad i = do
  pads <- B.gamepads
  pure (maybe padIdle (readOr padIdle <<< readPad) (pads !! i))
  where
  -- anything that is not as the standard says makes the controller an idle one
  readPad p = do
    buttons <- p ! "buttons"
    axes <- p ! "axes"
    let
      -- a button or axis that this controller does not have counts as not pressed
      bt k = readOr false (buttons ! k >>= readProp "pressed" >>= readBoolean)
      ax k = readOr 0.0 (axes ! k >>= readNumber)
    pure
      { ok: true
      , l: any bt padControls.left || ax stickAxis.x < -stickThreshold
      , r: any bt padControls.right || ax stickAxis.x > stickThreshold
      , d: any bt padControls.down || ax stickAxis.y > stickThreshold
      , h: any bt padControls.drop
      , rr: any bt padControls.turnRight
      , rl: any bt padControls.turnLeft
      }
