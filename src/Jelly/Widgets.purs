-- | What the controls of the page are made of: buttons of which one is pressed, sliders, menus,
-- | and the bubble that explains a setting. `Jelly.Setup` and `Jelly.CpuCards` use them.
module Jelly.Widgets
  ( choose, segment, buttonRow, plainButton
  , Slider, slider, sliderId, setRange, menu
  , offerKept
  , helpButton, showBubble, hideBubble
  ) where

import Prelude

import Data.Array (cons, find, mapWithIndex, zip)
import Data.Foldable (for_)
import Data.Maybe (Maybe, maybe)
import Data.Number as Number
import Data.Number.Format (toString)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App, G, seatsInPlay)
import Jelly.Config (Range)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Look (bubbleGap)
import Jelly.Players (Seat)
import Jelly.Settings as S
import Jelly.Text as T

-- | Put a choice into the game's state and save it.
choose :: forall a. App -> S.Choice a -> (a -> G -> G) -> a -> Effect Unit
choose app choice put x = Ref.modify_ (put x) app.g *> S.save choice x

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
  let press v = for_ buttons \(Tuple button x) -> D.setAttr button "aria-pressed" (show (x == v))
  for_ first press
  for_ buttons \(Tuple button x) -> D.onClick button (press x *> act x)
  pure press

plainButton :: String -> Effect D.Element
plainButton = D.create "button" [ Tuple "type" "button" ]

-- | What a slider offers, where it stands at first, how the label beside it says that, and
-- | what a move does.
type Slider = { range :: Range, start :: Number, say :: Number -> String, move :: Number -> Effect Unit }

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

-- | Give a slider its limits and its value (in this order, or the browser would clamp it).
setRange :: D.Element -> Range -> Number -> Effect Unit
setRange el range start = do
  for_ [ Tuple "min" range.lo, Tuple "max" range.hi, Tuple "step" range.step ] \(Tuple name x) -> D.setAttr el name (toString x)
  D.setValue el (toString start)

-- | A menu: its choices, the one in force, and what a change does.
menu :: String -> Array { value :: String, label :: String } -> String -> (String -> Effect Unit) -> Effect Unit
menu id options current act = do
  el <- D.byId id
  D.setOptions el options
  D.setValue el current
  D.onChange el act

-- | Fill the menu that each seat of a kind has for things kept by number: the first choice is
-- | to go by what is in use. (`Jelly.Setup` makes the menus; `id` names the one of a seat, and
-- | `now` is what the seats have chosen. One that is no longer kept shows as the first choice.)
offerKept
  :: App
  -> { to :: Seat -> Boolean, id :: Int -> String, now :: G -> Array (Maybe Int), inUse :: String, kept :: Array { id :: Int, label :: String } }
  -> Effect Unit
offerKept app o = do
  g <- Ref.read app.g
  let options = cons { value: "", label: o.inUse } (map (\k -> { value: show k.id, label: k.label }) o.kept)
  for_ (zip (seatsInPlay g) (mapWithIndex Tuple (o.now g))) \(Tuple seat (Tuple i chosen)) -> when (o.to seat) do
    el <- D.byId (o.id i)
    D.setOptions el options
    D.setValue el (maybe "" show (chosen >>= \c -> find (_ == c) (map _.id o.kept)))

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
  D.setText bubble text
  D.setHidden bubble false
  a <- D.bounds about
  size <- D.bounds bubble
  win <- D.windowSize
  let
    middle = a.left + a.width / 2.0
    left = max bubbleGap (min (win.w - size.width - bubbleGap) (middle - size.width / 2.0))
    above = a.top - size.height - bubbleGap
    fits = above >= bubbleGap
    px n = toString n <> "px"
  D.setAttr bubble "class" (if fits then "above" else "below")
  D.setStyle bubble ("left:" <> px left <> ";top:" <> px (if fits then above else a.top + a.height + bubbleGap) <> ";--tip:" <> px (middle - left))

hideBubble :: Effect Unit
hideBubble = D.setHiddenId Id.bubble true
