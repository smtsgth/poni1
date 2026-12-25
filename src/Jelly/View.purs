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
  , showTab
  , placeSettings
  , tabs
  , matchTab
  , recordsTab
  ) where

import Prelude

import Data.Array (length, range, replicate)
import Data.Foldable (for_)
import Data.Int (floor, round, toNumber)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Core (Board, cols, visibleRows)
import Jelly.Dom (Element, appendTo, byId, clear, create, cssNumber, setHidden, setHiddenId, setPressedId, setStyle, setText, setTextId, windowSize)
import Jelly.Gfx (CanvasEl, Ctx, getContext, newCanvas, setSize)
import Jelly.Ids as Id
import Jelly.Logic (Env)
import Jelly.Render (Layers, drawBoard, drawNext, nextKey)
import Unsafe.Coerce (unsafeCoerce)

-- | The pieces of one board on the page. `cv`/`nx`/`bgCv` are the canvases (the same
-- | elements as `cvEl`/`nxEl`/`bgEl`, in the type the drawing library wants), `ctx`/`nctx` their
-- | contexts, `layers` the extra drawing layers (`Layers` of `Jelly.Render`).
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
  , shown :: Ref { score :: Int, pending :: Int, next :: String } -- what is on screen now
  }

-- | Cell size and preview size in device pixels, board height in CSS pixels.
type Sizes = { s :: Number, h :: Number, nxw :: Number, nxh :: Number }

-- | The page element that holds all boards.
boardsHost :: Effect Element
boardsHost = byId Id.boards

-- ---- layout (in CSS pixels unless noted) ----

-- | What the stylesheet (`index.html`) sets that the board sizes depend on: whether the
-- | layout is the narrow one, the room the side panel and the gap beside it take, the gap
-- | between boards, and what a board's padding and the gap before its preview add to its
-- | width.
type Css = { narrow :: Boolean, sidePanelRoom :: Number, boardGap :: Number, wellPadding :: Number }

readCss :: Effect Css
readCss = do
  narrow <- cssNumber "--narrow"
  sideWidth <- cssNumber "--side-w"
  stageGap <- cssNumber "--stage-gap"
  boardGap <- cssNumber "--board-gap"
  wellPad <- cssNumber "--well-pad"
  previewGap <- cssNumber "--preview-gap"
  pure { narrow: narrow == 1.0, sidePanelRoom: sideWidth + stageGap, boardGap, wellPadding: 2.0 * wellPad + previewGap }

-- | The widest the boards and side panel get together, the margin left and right of the
-- | page and the space around the boards.
pageMaxWidth :: Number
pageMaxWidth = 1500.0

pageMargin :: Number
pageMargin = 32.0

stageMargin :: Number
stageMargin = 28.0

-- | Height kept for the rest of the page, for one or several boards, narrow or wide.
reserved :: { narrowOne :: Number, narrowMany :: Number, wideOne :: Number, wideMany :: Number }
reserved = { narrowOne: 300.0, narrowMany: 150.0, wideOne: 230.0, wideMany: 170.0 }

-- | Height of the name and garbage rows above each board.
headerHeight :: { one :: Number, many :: Number }
headerHeight = { one: 56.0, many: 66.0 }

-- | A board with its preview is about `widthPerHeight` of its height wide, plus the
-- | well's padding and the gap (`Css.wellPadding`).
widthPerHeight :: Number
widthPerHeight = 0.72

minBoardHeight :: Number
minBoardHeight = 150.0

-- | With this many boards or more, at most `manyBoardsDpr` device pixels are drawn for
-- | each CSS pixel, to keep drawing fast.
manyBoards :: Int
manyBoards = 3

manyBoardsDpr :: Number
manyBoardsDpr = 1.5

-- | The next-pair preview, as shares of the board's height.
previewShare :: { width :: Number, height :: Number }
previewShare = { width: 0.2, height: 0.54 }

-- | Garbage icons: a huge one stands for `hugeGarbage` jellies and a large one for
-- | `largeGarbage`; at most `hugeIconsMax` huge ones are shown.
hugeGarbage :: Int
hugeGarbage = 30

largeGarbage :: Int
largeGarbage = 6

hugeIconsMax :: Int
hugeIconsMax = 6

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
  pure { root, cvEl, nxEl, cv, nx, ctx, nctx, bgEl, bgCv, layers, sc, gar, ov, shown }

-- | Columns of boards on a narrow screen with more players than that.
narrowColumns :: Int
narrowColumns = 2

-- | Fit the boards to the window and return the sizes to draw at. The boards go in a row
-- | (two by two on a narrow screen with three or more); each board's height is the largest
-- | that fits, in steps of the visible rows so that a cell is a whole number of pixels, and
-- | the canvases are made `devicePixelRatio` times larger than their CSS size for sharpness
-- | (at most `manyBoardsDpr` with many boards). A resized canvas is blank, so the remembered
-- | drawing states are reset.
layout :: Array BoardView -> Effect Sizes
layout vs = do
  win <- windowSize
  css <- readCss
  let
    n = max 1 (length vs)
    narrow = css.narrow
    across = if narrow && n > narrowColumns then narrowColumns else n
    down = (n + across - 1) / across
    sideW = if narrow then 0.0 else css.sidePanelRoom
    availW = min (win.w - pageMargin) pageMaxWidth - sideW - stageMargin
    perW = (availW - toNumber (across - 1) * css.boardGap) / toNumber across
    reserve = if narrow then (if n > 1 then reserved.narrowMany else reserved.narrowOne) else (if n > 1 then reserved.wideMany else reserved.wideOne)
    capH = (win.h - reserve) / toNumber down - (if n > 1 then headerHeight.many else headerHeight.one)
    h0 = min capH ((perW - css.wellPadding) / widthPerHeight)
    h = max minBoardHeight (toNumber (floor (h0 / toNumber visibleRows) * visibleRows))
    dpr = if n >= manyBoards then min manyBoardsDpr win.dpr else win.dpr
    s = toNumber (round (h * dpr / toNumber visibleRows))
    nxw = toNumber (round (h * previewShare.width * dpr))
    nxh = toNumber (round (h * previewShare.height * dpr))
    boardW = h * toNumber cols / toNumber visibleRows
  host <- boardsHost
  setStyle host ("grid-template-columns:repeat(" <> show across <> ",auto)")
  for_ vs \v -> do
    setStyle v.cvEl (px "width" boardW <> px "height" h)
    setStyle v.bgEl (px "width" boardW <> px "height" h)
    setStyle v.nxEl (px "width" (toNumber (round (h * previewShare.width))) <> px "height" (toNumber (round (h * previewShare.height))))
    for_ [ v.cv, v.bgCv, v.layers.pileEl ] \c -> setSize c (round (toNumber cols * s)) (round (toNumber visibleRows * s))
    Ref.write { bg: "", pile: "" } v.layers.keys -- resized canvases are blank
    setSize v.nx (round nxw) (round nxh)
    Ref.modify_ (_ { next = "?" }) v.shown -- a resized canvas is blank
    setStyle v.root (px "width" (boardW + h * previewShare.width + css.wellPadding))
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
      icons = replicate (min hugeIconsMax (p / hugeGarbage)) "g30" <> replicate ((p `mod` hugeGarbage) / largeGarbage) "g6" <> replicate (p `mod` largeGarbage) "g1"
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
showPanel = case _ of
  NoPanel -> setHiddenId Id.overlay true
  SetupPanel -> cover true
  ResultPanel title sub -> do
    setTextId Id.resultTitle title
    setTextId Id.resultText sub
    cover false
  where
  -- the overlay, with the setup box or the result box in it
  cover setup = do
    setHiddenId Id.setupBox (not setup)
    setHiddenId Id.resultBox setup
    setHiddenId Id.overlay false

-- ---- the settings' tabs ----

-- | The match (players and seats), the game, the ordinary CPUs, the neural CPU's learning,
-- | the looks and sound, and the records.
tabs :: Int
tabs = 6

matchTab :: Int
matchTab = 0

gameTab :: Int
gameTab = 1

recordsTab :: Int
recordsTab = 5

-- | Show one tab of the settings.
showTab :: Int -> Effect Unit
showTab k = for_ (range 0 (tabs - 1)) \i -> do
  setPressedId (Id.tabButton i) (i == k)
  setHiddenId (Id.tabPanel i) (i /= k)

-- | The settings are one set of elements, shown on the setup screen and, while a game is
-- | paused, on the pause screen (without the tab for the match, which is under way).
placeSettings :: Boolean -> Effect Unit
placeSettings paused = do
  host <- byId (if paused then Id.pauseSlot else Id.setupSlot)
  byId Id.settings >>= appendTo host
  showTab (if paused then gameTab else matchTab)

