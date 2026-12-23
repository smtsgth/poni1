-- | The page around the game: board elements, their sizes, and overlays.
-- |
-- | Each player gets a `BoardView`, a small tree of page elements made by `makeBoard`:
-- | a header (name, score), the garbage icons, and the well (a background canvas, the
-- | board canvas, and an overlay for words such as "かち！") next to the next-pair canvas.
-- | `layout` sizes everything to the window; `drawView` paints one board each frame and
-- | touches the page's text and icons only when a value changed (`shown` remembers what is
-- | on screen), because changing page elements is far slower than painting a canvas.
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
import Jelly.Gfx (CanvasEl, Ctx, getContext, newCanvas, setSize)
import Jelly.Logic (Env)
import Jelly.Render (Layers, drawBoard, drawNext, nextKey)
import Unsafe.Coerce (unsafeCoerce)

-- | The pieces of one board on the page. `cv`/`nx`/`bgCv` are the canvases (the same
-- | elements as `cvEl`/`nxEl`/`bgEl`, in the type the drawing library wants), `ctx`/`nctx` their
-- | contexts, `layers` the extra drawing layers (`Jelly.Render.Layers`).
type BoardView =
  { root :: Element
  , cvEl :: Element
  , nxEl :: Element
  , cv :: CanvasEl
  , nx :: CanvasEl
  , ctx :: Ctx
  , nctx :: Ctx
  , bgEl :: Element
  , bgCv :: CanvasEl
  , layers :: Layers
  , sc :: Element
  , gar :: Element
  , ov :: Element
  , nm :: Element
  , shown :: Ref { score :: Int, pending :: Int, next :: String } -- what is on screen now
  }

-- | Cell size and preview size in device pixels, board height in CSS pixels.
type Sizes = { s :: Number, h :: Number, nxw :: Number, nxh :: Number }

-- | The page element that holds all boards.
boardsHost :: Effect Element
boardsHost = byId "boards"

-- | Remove every board from the page (before building new ones).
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
  bgEl <- el "canvas" "bgl" ""
  cvEl <- el "canvas" "cv" ""
  ov <- create "div" [ Tuple "class" "bov", Tuple "hidden" "" ] ""
  nxEl <- el "canvas" "nx" ""
  for_ [ nm, sc ] (appendTo ph)
  for_ [ bgEl, cvEl, ov ] (appendTo well)
  for_ [ well, nxEl ] (appendTo pb)
  for_ [ ph, gar, pb ] (appendTo root)
  appendTo host root
  shown <- Ref.new { score: 0, pending: 0, next: "?" }
  let
    -- the canvas library has its own type for the same <canvas> element
    cv = unsafeCoerce cvEl
    nx = unsafeCoerce nxEl
    bgCv = unsafeCoerce bgEl
  ctx <- getContext cv
  nctx <- getContext nx
  bg <- getContext bgCv
  pileEl <- newCanvas 1 1
  pile <- getContext pileEl
  keys <- Ref.new { bg: "", pile: "" }
  let layers = { bg, pile, pileEl, keys }
  pure { root, cvEl, nxEl, cv, nx, ctx, nctx, bgEl, bgCv, layers, sc, gar, ov, nm, shown }

-- | Fit the boards to the window and return the sizes to draw at. The boards go in a row
-- | (two by two on a narrow screen with three or more); each board's height is the largest
-- | that fits, in steps of 12 so that a cell is a whole number of pixels, and the canvases
-- | are made `devicePixelRatio` times larger than their CSS size for sharpness (at most
-- | 1.5 with three or more boards, to keep drawing fast). A resized canvas is blank, so the
-- | remembered drawing states are reset.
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
    capH = (win.h - reserve) / toNumber rows - (if n > 1 then 66.0 else 56.0)
    h0 = min capH ((perW - 20.0) / 0.72)
    h = max 150.0 (toNumber (floor (h0 / 12.0) * 12))
    -- with three or four boards, draw at most 1.5 device pixels per CSS pixel
    dpr = if n >= 3 then min 1.5 win.dpr else win.dpr
    s = toNumber (round (h * dpr / 12.0))
    nxw = toNumber (round (h * 0.2 * dpr))
    nxh = toNumber (round (h * 0.54 * dpr))
  host <- boardsHost
  setStyle host ("grid-template-columns:repeat(" <> show cols <> ",auto)")
  for_ vs \v -> do
    setStyle v.cvEl (px "width" (h / 2.0) <> px "height" h)
    setStyle v.bgEl (px "width" (h / 2.0) <> px "height" h)
    setStyle v.nxEl (px "width" (toNumber (round (h * 0.2))) <> px "height" (toNumber (round (h * 0.54))))
    for_ [ v.cv, v.bgCv, v.layers.pileEl ] \c -> setSize c (round (6.0 * s)) (round (12.0 * s))
    Ref.write { bg: "", pile: "" } v.layers.keys -- resized canvases are blank
    setSize v.nx (round nxw) (round nxh)
    Ref.modify_ (_ { next = "?" }) v.shown -- a resized canvas is blank
    setStyle v.root (px "width" (h / 2.0 + h * 0.2 + 20.0))
  pure { s, h, nxw, nxh }
  where
  px k v = k <> ":" <> show v <> "px;"

-- | Draw one board and its preview; touch the score and garbage icons only when they change.
drawView :: BoardView -> Sizes -> Number -> Env -> Board -> Effect Unit
drawView v z now env b = do
  drawBoard v.layers v.ctx z.s now env b
  shown <- Ref.read v.shown
  let next = nextKey now env b
  when (shown.next /= next) $ drawNext v.nctx z.nxw z.nxh now env b
  when (shown.score /= b.score) $ setText v.sc (show b.score)
  when (shown.pending /= b.pending) do
    let
      p = b.pending
      icons = replicate (min 6 (p / 30)) "g30" <> replicate ((p `mod` 30) / 6) "g6" <> replicate (p `mod` 6) "g1"
    clear v.gar
    for_ icons \c -> create "i" [ Tuple "class" c ] "" >>= appendTo v.gar
  Ref.write { score: b.score, pending: b.pending, next } v.shown

-- | Big word over one board ("かち！", "まけ…").
banner :: BoardView -> String -> Effect Unit
banner v s = do
  setText v.ov s
  setHidden v.ov false

-- | What covers the boards: the setup menu, a result (title and text), or nothing.
data Panel = SetupPanel | ResultPanel String String | NoPanel

-- | Show a panel: hide or show the overlay, the setup box and the result box as needed.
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
