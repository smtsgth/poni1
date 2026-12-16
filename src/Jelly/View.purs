-- | The page around the game: board elements, their sizes, and overlays.
module Jelly.View
  ( BoardView
  , Sizes
  , Panel(..)
  , makeBoard
  , clearBoards
  , layout
  , drawView
  , banner
  , showPanel
  ) where

import Prelude

import Data.Array (length, replicate)
import Data.Foldable (for_)
import Data.Int (floor, round, toNumber)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Core (Board)
import Jelly.Dom (Element, appendTo, byId, clear, create, setHidden, setStyle, setText, windowSize)
import Jelly.Gfx (CanvasEl, getContext, setSize)
import Jelly.Logic (Env)
import Jelly.Render (drawBoard, drawNext)
import Unsafe.Coerce (unsafeCoerce)

type BoardView =
  { root :: Element
  , cvEl :: Element
  , nxEl :: Element
  , cv :: CanvasEl
  , nx :: CanvasEl
  , sc :: Element
  , gar :: Element
  , ov :: Element
  , nm :: Element
  , garShown :: Ref Int -- pending garbage the icons currently show
  }

-- | Cell size and preview size in device pixels, board height in CSS pixels.
type Sizes = { s :: Number, h :: Number, nxw :: Number, nxh :: Number }

boardsHost :: Effect Element
boardsHost = byId "boards"

clearBoards :: Effect Unit
clearBoards = boardsHost >>= clear

-- | Add one board (name, score, garbage icons, well and preview) to the page.
makeBoard :: String -> Effect BoardView
makeBoard label = do
  host <- boardsHost
  let el tag cls txt = create tag [ Tuple "class" cls ] txt
  root <- el "div" "pl" ""
  ph <- el "div" "ph" ""
  nm <- el "b" "nm" label
  sc <- el "span" "sc" "0"
  gar <- el "div" "gar" ""
  pb <- el "div" "pb" ""
  well <- el "div" "well" ""
  cvEl <- el "canvas" "cv" ""
  ov <- create "div" [ Tuple "class" "bov", Tuple "hidden" "" ] ""
  nxEl <- el "canvas" "nx" ""
  for_ [ nm, sc ] (appendTo ph)
  for_ [ cvEl, ov ] (appendTo well)
  for_ [ well, nxEl ] (appendTo pb)
  for_ [ ph, gar, pb ] (appendTo root)
  appendTo host root
  garShown <- Ref.new (-1)
  -- the canvas library has its own type for the same <canvas> element
  pure { root, cvEl, nxEl, cv: unsafeCoerce cvEl, nx: unsafeCoerce nxEl, sc, gar, ov, nm, garShown }

-- | Fit the boards to the window and return the sizes to draw at.
layout :: Array BoardView -> Effect Sizes
layout vs = do
  win <- windowSize
  let
    n = max 1 (length vs)
    narrow = win.w < 760.0
    cols = if narrow && n > 2 then 2 else n
    rows = (n + cols - 1) / cols
    sideW = if narrow then 0.0 else 190.0
    availW = min (win.w - 32.0) 1500.0 - sideW - 28.0
    perW = (availW - toNumber (cols - 1) * 12.0) / toNumber cols
    reserve = if narrow then (if n > 1 then 150.0 else 300.0) else (if n > 1 then 170.0 else 230.0)
    capH = (win.h - reserve) / toNumber rows - (if n > 1 then 54.0 else 44.0)
    h0 = min capH ((perW - 8.0) / 0.72)
    h = max 150.0 (toNumber (floor (h0 / 12.0) * 12))
    s = toNumber (round (h * win.dpr / 12.0))
    nxw = toNumber (round (h * 0.2 * win.dpr))
    nxh = toNumber (round (h * 0.54 * win.dpr))
  host <- boardsHost
  setStyle host ("grid-template-columns:repeat(" <> show cols <> ",auto)")
  for_ vs \v -> do
    setStyle v.cvEl (px "width" (h / 2.0) <> px "height" h)
    setStyle v.nxEl (px "width" (toNumber (round (h * 0.2))) <> px "height" (toNumber (round (h * 0.54))))
    setSize v.cv (round (6.0 * s)) (round (12.0 * s))
    setSize v.nx (round nxw) (round nxh)
    setStyle v.root (px "width" (h / 2.0 + h * 0.2 + 8.0))
  pure { s, h, nxw, nxh }
  where
  px k v = k <> ":" <> show v <> "px;"

-- | Draw one board, its preview, score and garbage icons.
drawView :: BoardView -> Sizes -> Int -> Number -> Env -> Board -> Effect Unit
drawView v z theme now env b = do
  ctx <- getContext v.cv
  drawBoard ctx z.s theme now env b
  nctx <- getContext v.nx
  drawNext nctx z.nxw z.nxh now env b
  setText v.sc (show b.score)
  shown <- Ref.read v.garShown
  when (shown /= b.pending) do
    let
      p = b.pending
      icons = replicate (min 6 (p / 30)) "g30" <> replicate ((p `mod` 30) / 6) "g6" <> replicate (p `mod` 6) "g1"
    clear v.gar
    for_ icons \c -> create "i" [ Tuple "class" c ] "" >>= appendTo v.gar
    Ref.write p v.garShown

-- | Big word over one board ("かち！", "まけ…").
banner :: BoardView -> String -> Effect Unit
banner v s = do
  setText v.ov s
  setHidden v.ov false

-- | What covers the boards: the setup menu, a result, or nothing.
data Panel = SetupPanel | ResultPanel String String | NoPanel

showPanel :: Panel -> Effect Unit
showPanel panel = do
  ov <- byId "ov"
  setup <- byId "setup"
  res <- byId "result"
  case panel of
    NoPanel -> setHidden ov true
    SetupPanel -> do
      setHidden res true
      setHidden setup false
      setHidden ov false
    ResultPanel title sub -> do
      byId "rt" >>= \el -> setText el title
      byId "rp" >>= \el -> setText el sub
      setHidden setup true
      setHidden res false
      setHidden ov false
