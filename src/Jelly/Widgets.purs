-- | What the controls of the page are made of: buttons of which one is pressed, sliders, menus,
-- | and the bubble that explains a setting. `Jelly.Setup` and `Jelly.CpuCards` use them.
module Jelly.Widgets
  ( choose, adjust, segment, buttonRow, plainButton
  , Slider, SliderOf, slider, sliderId, wholeSliderId, wholeRange, setRange, menu
  , helpButton, showBubble, hideBubble
  ) where

import Prelude

import Data.Symbol (class IsSymbol)
import Prim.Row (class Cons)
import Record (get, set)
import Type.Proxy (Proxy(..))

import Data.Foldable (for_)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe)
import Data.Number (abs)
import Data.Number as Number
import Data.Number.Format (toString)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App, GRow)
import Jelly.Config (Range)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Keys (wheelStep)
import Jelly.Look (bubbleGap)
import Jelly.Settings as S
import Jelly.Text as T

-- | Put a choice into the game's state, in the field named first (`choose @"pop" app …`), and
-- | save it.
choose :: forall @field a others. IsSymbol field => Cons field a others GRow => App -> S.Choice a -> a -> Effect Unit
choose app choice x = Ref.modify_ (set (Proxy :: _ field) x) app.g *> S.save choice x

-- | Change such a choice from what it is now, for one that is a list of which only a part changes.
adjust :: forall @field a others. IsSymbol field => Cons field a others GRow => App -> S.Choice a -> (a -> a) -> Effect Unit
adjust app choice change = do
  g <- Ref.read app.g
  choose @field app choice (change (get (Proxy :: _ field) g))

-- | Buttons of which one is pressed, each with the value it stands for; `act` is given the
-- | value of the button that is clicked.
segment :: forall a. Eq a => Array (Tuple String a) -> a -> (a -> Effect Unit) -> Effect Unit
segment buttons first act = do
  press first
  for_ buttons \(Tuple id x) -> D.onClickId id (press x *> act x)
  where
  press v = for_ buttons \(Tuple id x) -> D.setPressedId id (x == v)

-- | Buttons side by side, one pressed (or none of them), added to an element; `act` is given
-- | the value of the button that is clicked. Gives back the way to press another one.
buttonRow :: forall a. Eq a => D.Element -> Array (Tuple String a) -> Maybe a -> (a -> Effect Unit) -> Effect (a -> Effect Unit)
buttonRow host options first act = do
  buttons <- for options \(Tuple name x) -> do
    button <- plainButton name
    D.appendTo host button
    pure (Tuple button x)
  let press v = for_ buttons \(Tuple button x) -> D.setPressed button (x == v)
  for_ first press
  for_ buttons \(Tuple button x) -> D.onClick button (press x *> act x)
  pure press

-- | A button that is not on the page yet.
plainButton :: String -> Effect D.Element
plainButton = D.create "button" [ Tuple "type" "button" ]

-- | What a slider offers, where it stands at first, how the label beside it says that, and
-- | what a move does.
type Slider = SliderOf Number

-- | The same for any kind of value a slider can stand for.
type SliderOf a = { range :: Range, start :: a, say :: a -> String, move :: a -> Effect Unit }

-- | Connect a slider and its label, two elements of the page.
slider :: D.Element -> D.Element -> Slider -> Effect Unit
slider el label s = do
  setRange el s.range s.start
  D.setText label (s.say s.start)
  D.onInput el \v -> for_ (Number.fromString v) \x -> s.move x *> D.setText label (s.say x)

-- | The same, by their ids.
sliderId :: String -> String -> Slider -> Effect Unit
sliderId id labelId s = do
  el <- D.byId id
  label <- D.byId labelId
  slider el label s

-- | The same for whole numbers.
wholeSliderId :: String -> String -> SliderOf Int -> Effect Unit
wholeSliderId id labelId s = sliderId id labelId
  { range: s.range, start: toNumber s.start, say: s.say <<< round, move: s.move <<< round }

-- | Every whole number from one to another.
wholeRange :: Int -> Int -> Range
wholeRange lo hi = { lo: toNumber lo, hi: toNumber hi, step: 1.0 }

-- | Give a slider its limits and its value (in this order, or the browser would clamp it).
setRange :: D.Element -> Range -> Number -> Effect Unit
setRange el range start = do
  for_ [ Tuple "min" range.lo, Tuple "max" range.hi, Tuple "step" range.step ] \(Tuple name x) -> D.setAttr el name (toString x)
  D.setValue el (toString start)

-- | A menu: its choices, the one in force, and what a change does. Turning the wheel over it
-- | chooses the next item or the one before.
menu :: String -> Array { value :: String, label :: String } -> String -> (String -> Effect Unit) -> Effect Unit
menu id options current act = do
  el <- D.byId id
  D.setOptions el options
  D.setValue el current
  D.onChange el act
  turned <- Ref.new 0.0
  D.onWheel el \by -> do
    -- small turns add up, until the wheel turns the other way
    sofar <- Ref.read turned
    let now = if sofar * by < 0.0 then by else sofar + by
    if abs now < wheelStep then Ref.write now turned
    else do
      Ref.write 0.0 turned
      moved <- D.stepSelect el (if now > 0.0 then 1 else -1)
      when moved (D.getValue el >>= act)

-- ---- the bubble ----

-- | A "?" that shows what something is for in a bubble beside it.
helpButton :: T.Words -> Effect D.Element
helpButton words = do
  button <- D.create "button" [ Tuple "type" "button", Tuple "class" "help", Tuple "aria-label" (T.explain words) ] T.helpMark
  D.onPoint button (showBubble button words.hint) hideBubble
  pure button

-- | The bubble is one element of the page, moved to whatever it is about: above it, or below
-- | where there is no room, and inside the window.
showBubble :: D.Element -> String -> Effect Unit
showBubble about text = do
  bubble <- D.byId Id.bubble
  -- it must be shown with its text before its size can be measured
  D.setText bubble text
  D.setHidden bubble false
  a <- D.bounds about
  size <- D.bounds bubble
  win <- D.windowSize
  let
    -- over the middle of what it is about, but not out of the window at either side
    middle = a.left + a.width / 2.0
    left = max bubbleGap (min (win.w - size.width - bubbleGap) (middle - size.width / 2.0))
    -- `--tip` is where its little point goes, still at that middle
    above = a.top - size.height - bubbleGap
    fits = above >= bubbleGap
    px n = toString n <> "px"
  D.setAttr bubble "class" (if fits then "above" else "below")
  D.setStyle bubble ("left:" <> px left <> ";top:" <> px (if fits then above else a.top + a.height + bubbleGap) <> ";--tip:" <> px (middle - left))

-- | Put the bubble away.
hideBubble :: Effect Unit
hideBubble = D.setHiddenId Id.bubble true
