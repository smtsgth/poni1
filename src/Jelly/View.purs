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
  , Canvas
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
  , recordsTab
  , settingsTab
  , neuralTab
  , openTab
  ) where

import Prelude

import Data.Maybe (fromMaybe)
import Data.Array (filterA, head, length, range, replicate)
import Data.Foldable (for_)
import Data.Int (floor, round, toNumber)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Core (Board, cols, visibleRows)
import Jelly.Dom (Element, addNew, appendTo, byId, clear, create, cssNumber, setHidden, setHiddenId, setPressedId, setStyle, setText, setTextId, windowSize, isHidden)
import Jelly.Gfx (CanvasEl, Ctx, getContext, newCanvas, setSize)
import Jelly.Ids as Id
import Jelly.Logic (Env)
import Jelly.Look (headerHeight, hugeGarbage, hugeIconsMax, largeGarbage, manyBoards, manyBoardsDpr, minBoardHeight, narrowColumns, pageMargin, pageMaxWidth, previewShare, reserved, stageMargin, widthPerHeight)
import Jelly.Render (Layers, blank, drawBoard, drawNext, nextKey)
import Unsafe.Coerce (unsafeCoerce)

-- | A canvas of the page: the element, the same one in the type the drawing library wants, and
-- | its context.
type Canvas = { el :: Element, cv :: CanvasEl, ctx :: Ctx }

-- | A new canvas with this class.
makeCanvas :: String -> Effect Canvas
makeCanvas cls = do
  el <- create "canvas" [ Tuple "class" cls ] ""
  let cv = unsafeCoerce el
  ctx <- getContext cv
  pure { el, cv, ctx }

-- | The pieces of one board on the page: its canvases (the board, the background under it and
-- | the next pairs), the extra drawing layers (`Layers` of `Jelly.Render`), and the elements
-- | for the score, the garbage icons and the words over the board.
type BoardView =
  { root :: Element
  , board :: Canvas
  , bg :: Canvas
  , next :: Canvas
  , layers :: Layers
  , score :: Element
  , garbage :: Element
  , words :: Element
  , shown :: Ref { score :: Int, pending :: Int, next :: String } -- what is on screen now
  }

-- | Cell size and preview size in device pixels, board height in CSS pixels.
type Sizes = { s :: Number, h :: Number, nxw :: Number, nxh :: Number }

-- | The page element that holds all boards.
boardsHost :: Effect Element
boardsHost = byId Id.boards

-- ---- layout (in CSS pixels unless noted) ----

-- | What the stylesheet (`css/theme.css`) sets that the board sizes depend on: whether the
-- | layout is the narrow one, the room the side panel and the gap beside it take, the gap
-- | between boards, and what a board's padding and the gap before its preview add to its
-- | width.
type Css = { narrow :: Boolean, sidePanelRoom :: Number, boardGap :: Number, wellPadding :: Number }

-- | Read those values as they are now (they change with the window's width).
readCss :: Effect Css
readCss = do
  narrow <- cssNumber "--narrow"
  sideWidth <- cssNumber "--side-w"
  stageGap <- cssNumber "--stage-gap"
  boardGap <- cssNumber "--board-gap"
  wellPad <- cssNumber "--well-pad"
  previewGap <- cssNumber "--preview-gap"
  pure { narrow: narrow == 1.0, sidePanelRoom: sideWidth + stageGap, boardGap, wellPadding: 2.0 * wellPad + previewGap }

-- | Remove every board from the page (before building new ones).
clearBoards :: Effect Unit
clearBoards = boardsHost >>= clear

-- | Add one board (name, score, garbage icons, well and preview) to the page.
makeBoard :: String -> Effect BoardView
makeBoard label = do
  host <- boardsHost
  let el tag cls txt = create tag [ Tuple "class" cls ] txt
  -- the parts: a line with the name and the score, the announced garbage, and below them the
  -- well (pattern, jellies and words one over the other) beside the next pairs
  root <- el "div" "pl" ""
  ph <- el "div" "ph" ""
  name <- el "b" "nm" label
  score <- el "span" "sc" "0"
  garbage <- el "div" "gar" ""
  pb <- el "div" "pb" ""
  well <- el "div" "well" ""
  bg <- makeCanvas "bgl"
  board <- makeCanvas "cv"
  words <- create "div" [ Tuple "class" "bov", Tuple "hidden" "" ] ""
  next <- makeCanvas "nx"
  -- put together, and onto the page
  for_ [ name, score ] (appendTo ph)
  for_ [ bg.el, board.el, words ] (appendTo well)
  for_ [ well, next.el ] (appendTo pb)
  for_ [ ph, garbage, pb ] (appendTo root)
  appendTo host root
  -- what the page shows now, so that it is only touched when something has changed
  shown <- Ref.new { score: 0, pending: 0, next: "?" }
  -- the resting jellies are painted here and copied (`Render.paintRest`)
  pileEl <- newCanvas 1 1
  pile <- getContext pileEl
  restEl <- newCanvas 1 1
  rest <- getContext restEl
  keys <- Ref.new blank
  pure { root, board, bg, next, layers: { bg: bg.ctx, pile, pileEl, rest, restEl, keys }, score, garbage, words, shown }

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
    -- how many boards go side by side, and in how many rows
    n = max 1 (length vs)
    narrow = css.narrow
    across = if narrow && n > narrowColumns then narrowColumns else n
    down = (n + across - 1) / across
    -- the width one board may take: what the window leaves beside the side panel and the gaps
    sideW = if narrow then 0.0 else css.sidePanelRoom
    availW = min (win.w - pageMargin) pageMaxWidth - sideW - stageMargin
    perW = (availW - toNumber (across - 1) * css.boardGap) / toNumber across
    -- the height one may take: what is left under and over the rows, and under each board's name
    reserve = if narrow then (if n > 1 then reserved.narrowMany else reserved.narrowOne) else (if n > 1 then reserved.wideMany else reserved.wideOne)
    capH = (win.h - reserve) / toNumber down - (if n > 1 then headerHeight.many else headerHeight.one)
    -- the largest height that fits both ways, rounded down to whole pixels for a row
    h0 = min capH ((perW - css.wellPadding) / widthPerHeight)
    h = max minBoardHeight (toNumber (floor (h0 / toNumber visibleRows) * visibleRows))
    -- from CSS pixels to those of the screen: a cell, the preview, and the board's width
    dpr = if n >= manyBoards then min manyBoardsDpr win.dpr else win.dpr
    s = toNumber (round (h * dpr / toNumber visibleRows))
    nxw = toNumber (round (h * previewShare.width * dpr))
    nxh = toNumber (round (h * previewShare.height * dpr))
    boardW = h * toNumber cols / toNumber visibleRows
  host <- boardsHost
  setStyle host ("grid-template-columns:repeat(" <> show across <> ",auto)")
  for_ vs \v -> do
    for_ [ v.board, v.bg ] \c -> setStyle c.el (px "width" boardW <> px "height" h)
    -- the elements get their size on the page, the canvases theirs in pixels of the screen
    setStyle v.next.el (px "width" (toNumber (round (h * previewShare.width))) <> px "height" (toNumber (round (h * previewShare.height))))
    for_ [ v.board.cv, v.bg.cv, v.layers.pileEl, v.layers.restEl ] \c -> setSize c (round (toNumber cols * s)) (round (toNumber visibleRows * s))
    Ref.write blank v.layers.keys -- resized canvases are blank
    setSize v.next.cv (round nxw) (round nxh)
    Ref.modify_ (_ { next = "?" }) v.shown -- a resized canvas is blank
    setStyle v.root (px "width" (boardW + h * previewShare.width + css.wellPadding))
  pure { s, h, nxw, nxh }
  where
  px k v = k <> ":" <> show v <> "px;"

-- | Draw one board and its preview; touch the score and garbage icons only when they change.
drawView :: BoardView -> Sizes -> Number -> Env -> Board -> Effect Unit
drawView v z now env b = do
  drawBoard v.layers v.board.ctx z.s now env b
  shown <- Ref.read v.shown
  -- the parts beside the board are written again only when they have changed
  let next = nextKey now env b
  when (shown.next /= next) $ drawNext v.next.ctx z.nxw z.nxh now env b
  when (shown.score /= b.score) $ setText v.score (show b.score)
  when (shown.pending /= b.pending) do
    let
      -- the fewest icons for the number: the huge ones first (only so many fit), then large, then
      -- small ones
      p = b.pending
      icons = replicate (min hugeIconsMax (p / hugeGarbage)) "huge"
        <> replicate ((p `mod` hugeGarbage) / largeGarbage) "large"
        <> replicate (p `mod` largeGarbage) "small"
    clear v.garbage
    for_ icons \c -> addNew v.garbage "i" [ Tuple "class" c ] ""
  Ref.write { score: b.score, pending: b.pending, next } v.shown

-- | Big word over one board ("かち！", "まけ…").
banner :: BoardView -> String -> Effect Unit
banner v s = do
  setText v.words s
  setHidden v.words false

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

-- | The match (players and seats), the game's settings, the CPUs, the neural CPU's learning,
-- | the looks and sound, and the records.
tabs :: Int
tabs = 6

-- | Shown first on the setup screen.
matchTab :: Int
matchTab = 0

-- | The game's settings: shown first on the pause screen, and where sharing and backups are.
settingsTab :: Int
settingsTab = 1

-- | The neural CPU's learning and weights.
neuralTab :: Int
neuralTab = 3

-- | Shown after a replay.
recordsTab :: Int
recordsTab = 5

-- | The number of the tab that is open.
openTab :: Effect Int
openTab = do
  open <- filterA (\k -> byId (Id.tabPanel k) >>= map not <<< isHidden) (range 0 (tabs - 1))
  pure (fromMaybe 0 (head open))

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
  showTab (if paused then settingsTab else matchTab)
