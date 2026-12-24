-- | Drawing of boards, jellies and the next-pair preview.
-- |
-- | A board is painted in layers, from back to front:
-- |   1. `bg`, a canvas under the board on the page: the grid dots and the cross over
-- |      the spawn column. Painted again only when the dot setting or the size changes.
-- |   2. `pile`, an off-screen canvas holding the bodies of joined jellies
-- |      (`Jelly.Render.Pile`). Painted again only when the resting jellies change
-- |      (`pileKey`), then copied onto the board each frame.
-- |   3. every cell's face and (for jellies not joined) body (`Jelly.Render.Blob`), moved by
-- |      its offset `oy` while it falls, squashed by `sq` as it lands, and shrunk while popping.
-- |   4. the falling pair with a faint ghost of where it would land.
-- |   5. flying lights (`parts`) and chain words (`texts`).
-- | Sizes are in pixels: `s` is the width of one cell; the board is `cols` cells wide and
-- | `visibleRows` high.
-- | `now` is the time in ms; it only drives the idle wobble and the blinking.
module Jelly.Render (Layers, drawBoard, drawNext, nextKey) where

import Prelude

import Data.Array (length, (!!), (..))
import Data.Foldable (for_)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (cos, sin)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Gfx (CanvasEl, Ctx, arc, beginPath, circle, clearRect, drawCanvas, fill, fillStyle, fillText, font, globalAlpha, lineTo, lineWidth, moveTo, restore, roundCaps, save, scale, stroke, strokeStyle, strokeText, translate, wholeCircle)
import Jelly.Core (Board, Grid, Pair, Phase(..), cellAt, cols, firstRow, ix, rows, spawnX, spawnY, visibleRows)
import Jelly.Effects (fullTurn, sparkOrb, sparkStar, textMs)
import Jelly.Logic (Env, childOf, fallOffset, ghostCells, inDanger, pairAt)
import Jelly.Render.Blob (blinking, blob, opts, palette)
import Jelly.Render.Pile (components, drawBodies, linked, pileKey)

-- | Extra canvases behind and for one board, and what each one shows now.
-- | `bg` lies under the board on the page; `pile` is off-screen.
type Layers =
  { bg :: Ctx
  , pile :: Ctx
  , pileEl :: CanvasEl
  , keys :: Ref { bg :: String, pile :: String }
  }

-- ---- the look of the board ----

-- | A popping jelly wobbles for `wobble` of the pop time (by `wobbleSize`, at
-- | `wobbleRate`), then shrinks away from `shrinkFrom` over `shrink` of it.
popLook :: { wobble :: Number, wobbleSize :: Number, wobbleRate :: Number, shrink :: Number, shrinkFrom :: Number }
popLook = { wobble: 0.6, wobbleSize: 0.08, wobbleRate: 30.0, shrink: 0.4, shrinkFrom: 1.15 }

-- | The faint picture of where the pair would land: its size and opacity.
ghostScale :: Number
ghostScale = 0.55

ghostAlpha :: Number
ghostAlpha = 0.3

-- | The falling pair's idle wobble: its period (ms, over 2π) and depth.
wobbleMs :: Number
wobbleMs = 180.0

wobbleDepth :: Number
wobbleDepth = 0.04

-- | The popped jellies' lights: an orb's glow and streak, a star's turn and arms, a ring's
-- | line (sizes are in radii or cells).
orbGlow :: { size :: Number, alpha :: Number, tailAlpha :: Number, tailWidth :: Number, tail :: Number, head :: Number }
orbGlow = { size: 2.2, alpha: 0.3, tailAlpha: 0.8, tailWidth: 1.4, tail: 9.0, head: 0.9 }

starShape :: { turn :: Number, arm :: Number, width :: Number, core :: Number }
starShape = { turn: 3.0, arm: 2.4, width: 0.5, core: 0.6 }

ringLine :: { alpha :: Number, width :: Number }
ringLine = { alpha: 0.8, width: 0.07 }

-- | The angle between the two arms of a star.
quarterTurn :: Number
quarterTurn = 1.5708

-- | Chain words: letter size (in cells), font, how they grow, settle, rise and fade (the
-- | shares of their life), the room kept from the board's edges, and their colours.
chainWord ::
  { size :: Number, font :: String, grow :: Number, peak :: Number, settle :: Number, settleBy :: Number
  , fadeFrom :: Number, fade :: Number, margin :: Number, rise :: Number, outline :: Number
  , ink :: String, colour :: String
  }
chainWord =
  { size: 0.53, font: "\"Mochiy Pop One\",sans-serif", grow: 0.15, peak: 1.2, settle: 0.2, settleBy: 0.2
  , fadeFrom: 0.7, fade: 0.3, margin: 1.7, rise: 0.7, outline: 0.12
  , ink: "#1b2142", colour: "#ffd23f"
  }

-- | Grid dots and the cross over the spawn column: colours and sizes (in cells).
dotColour :: String
dotColour = "rgba(40,30,90,.1)"

dotRadius :: Number
dotRadius = 0.05

cross :: { colour :: String, width :: Number, arm :: Number }
cross = { colour: "rgba(255,93,143,.7)", width: 0.07, arm: 0.18 }

-- | The preview is drawn at `cell` pixels a cell and then scaled to fit; its layout is
-- | in cells (`small` is the size of the second pair).
previewLook :: { cell :: Number, width :: Number, x :: Number, first :: Number, second :: Number, small :: Number }
previewLook = { cell: 120.0, width: 1.3, x: 0.65, first: 0.6, second: 2.55, small: 0.62 }

-- | The settled and falling jellies of the grid. The row `y - 0.5` puts a jelly's centre
-- | in the middle of its cell (row 0 is hidden above the top). While popping, a jelly
-- | wobbles for the first 60% of `popLen`, then shrinks away.
drawCells :: Layers -> Ctx -> Number -> Number -> Grid -> Number -> Number -> Boolean -> Effect Unit
drawCells layers g s now grid popT popLen danger = do
  let
    cs = components grid
    key = pileKey s grid
  keys <- Ref.read layers.keys
  when (keys.pile /= key) do
    clearRect layers.pile 0.0 0.0 (toNumber cols * s) (toNumber visibleRows * s)
    drawBodies layers.pile s grid cs.groups
    Ref.write keys { pile = key } layers.keys
  drawCanvas g layers.pileEl 0.0 0.0
  for_ (0 .. (rows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> case cellAt grid x y of
    Nothing -> pure unit
    Just c -> do
      let py = (toNumber y + c.oy - 0.5) * s
      when (py >= -s / 2.0) do
        let
          t = popT / max 1.0 popLen
          popped =
            if c.pop then
              opts
                { scale =
                    if t < popLook.wobble then 1.0 + popLook.wobbleSize * sin (t * popLook.wobbleRate)
                    else max 0.0 (1.0 - (t - popLook.wobble) / popLook.shrink) * popLook.shrinkFrom
                }
            else opts
          gid = fromMaybe (-1) (cs.comp !! ix x y)
          inGroup = gid >= 0 && maybe0 (map length (cs.groups !! gid)) > 1
          o = popped
            { sq = c.sq, worried = danger, faceOnly = inGroup
            , gloss = inGroup && not (linked grid x y 0 (-1)) && not (linked grid x y (-1) 0)
            }
        blob g s now ((toNumber x + 0.5) * s) py c.c o
  where
  maybe0 = fromMaybe 0

-- | Draw a board on `g`. The layer underneath carries the grid dots and the
-- | cross over the spawn column; it is painted again only when they change.
drawBoard :: Layers -> Ctx -> Number -> Number -> Env -> Board -> Effect Unit
drawBoard layers g s now env b = do
  let
    w = toNumber cols * s
    h = toNumber visibleRows * s
    bgKey = show env.grid <> "/" <> show s
  keys <- Ref.read layers.keys
  when (keys.bg /= bgKey) do
    clearRect layers.bg 0.0 0.0 w h
    boardMarks env.grid layers.bg s
    Ref.write keys { bg = bgKey } layers.keys
  clearRect g 0.0 0.0 w h
  drawCells layers g s now b.grid (if b.phase == Pop then b.popT else 0.0) env.pop (inDanger b)
  drawPiece g s now env b
  drawParticles g s b
  drawTexts g s w b

-- | The falling pair and, faintly, where it would land.
drawPiece :: Ctx -> Number -> Number -> Env -> Board -> Effect Unit
drawPiece g s now env b = case b.cur of
  Just cur | b.phase == Fall -> do
    let
      Tuple cx cy = childOf cur
      px x = (toNumber x + 0.5) * s
      py y = (y - 0.5) * s
      ghost = opts { noFace = true, scale = ghostScale }
      f = fallOffset env b
      wob = sin (now / wobbleMs) * wobbleDepth
    globalAlpha g ghostAlpha
    for_ (ghostCells b) \p -> blob g s now (px p.x) (py (toNumber p.y)) p.c ghost
    globalAlpha g 1.0
    blob g s now (px cx) (py (toNumber cy + f)) cur.b opts { sq = max 0.0 wob }
    blob g s now (px cur.x) (py (toNumber cur.y + f)) cur.a opts { glow = true }
  _ -> pure unit

-- | Lights flying off popped jellies: orbs with trails, stars and rings. `l` is how much
-- | life is left, from 1 to 0, and `d` a delay before one appears.
drawParticles :: Ctx -> Number -> Board -> Effect Unit
drawParticles g s b = do
  roundCaps g
  for_ b.parts \p -> when (p.d <= 0.0) do
    let
      x = p.x * s
      y = p.y * s
      r = p.r * s
      k = (palette p.c)
      a = max 0.0 p.l
      orb = do
        -- soft glow, a streak behind, then a bright head
        globalAlpha g (a * orbGlow.alpha)
        circle g x y (r * orbGlow.size) k.b
        globalAlpha g (a * orbGlow.tailAlpha)
        strokeStyle g k.b
        lineWidth g (r * orbGlow.tailWidth * a)
        beginPath g
        moveTo g (x - p.vx * orbGlow.tail * s) (y - p.vy * orbGlow.tail * s)
        lineTo g x y
        stroke g
        globalAlpha g a
        circle g x y (r * orbGlow.head * a) "#fff"
      star = do
        -- a four-point star turning slowly
        let
          turn = (1.0 - p.l) * starShape.turn
          arm = r * starShape.arm * a
          ray ang = do
            beginPath g
            moveTo g (x - cos ang * arm) (y - sin ang * arm)
            lineTo g (x + cos ang * arm) (y + sin ang * arm)
            stroke g
        globalAlpha g a
        strokeStyle g k.l
        lineWidth g (r * starShape.width)
        ray turn
        ray (turn + quarterTurn)
        circle g x y (r * starShape.core) "#fff"
      ring = do
        globalAlpha g (a * ringLine.alpha)
        strokeStyle g k.l
        lineWidth g (s * ringLine.width * a)
        beginPath g
        arc g x y r 0.0 fullTurn
        stroke g
    if p.k == sparkOrb then orb else if p.k == sparkStar then star else ring
  globalAlpha g 1.0

-- | Chain words that pop up and fade, kept inside the board's width `w`. A word grows,
-- | settles, drifts up and fades out (`chainWord`).
drawTexts :: Ctx -> Number -> Number -> Board -> Effect Unit
drawTexts g s w b = do
  font g (show (floor (s * chainWord.size)) <> "px " <> chainWord.font)
  for_ b.texts \t -> do
    let
      k = t.t / textMs
      sc = if k < chainWord.grow then k / chainWord.grow * chainWord.peak else chainWord.peak - chainWord.settleBy * min 1.0 ((k - chainWord.grow) / chainWord.settle)
      edge = s * chainWord.margin
    save g
    globalAlpha g (1.0 - max 0.0 ((k - chainWord.fadeFrom) / chainWord.fade))
    translate g (min (max (t.x * s) edge) (w - edge)) (t.y * s - k * s * chainWord.rise)
    scale g sc sc
    lineWidth g (s * chainWord.outline)
    strokeStyle g chainWord.ink
    strokeText g t.s 0.0 0.0
    fillStyle g chainWord.colour
    fillText g t.s 0.0 0.0
    restore g

-- | Grid dots (if `dots`) and the cross over the spawn column, painted into the cached background.
boardMarks :: Boolean -> Ctx -> Number -> Effect Unit
boardMarks dots g s = do
  fillStyle g dotColour
  when dots $ for_ (0 .. (visibleRows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> do
    beginPath g
    arc g ((toNumber x + 0.5) * s) ((toNumber y + 0.5) * s) (s * dotRadius) 0.0 wholeCircle
    fill g
  strokeStyle g cross.colour
  lineWidth g (s * cross.width)
  roundCaps g
  let
    mx = (toNumber spawnX + 0.5) * s
    my = (toNumber (spawnY - firstRow) + 0.5) * s
    q = s * cross.arm
  beginPath g
  moveTo g (mx - q) (my - q)
  lineTo g (mx + q) (my + q)
  moveTo g (mx + q) (my - q)
  lineTo g (mx - q) (my + q)
  stroke g

-- | Everything the preview shows; it needs drawing again only when this changes.
nextKey :: Number -> Env -> Board -> String
nextKey now env b
  | b.alive && b.phase /= Idle =
      let p1 = pairAt env b.qi
          p2 = pairAt env (b.qi + 1)
      in show [ p1.a, p1.b, p2.a, p2.b ] <> show (blinking (now / 1000.0))
  | otherwise = ""

-- | Next two pairs, stacked vertically. The jellies blink together.
drawNext :: Ctx -> Number -> Number -> Number -> Env -> Board -> Effect Unit
drawNext g w h now env b = do
  clearRect g 0.0 0.0 w h
  when (b.alive && b.phase /= Idle) do
    let
      s = previewLook.cell
      sc = w / (s * previewLook.width)
      show2 :: Int -> Pair -> Effect Unit
      show2 i p = do
        save g
        translate g (s * previewLook.x) (if i == 0 then s * previewLook.first else s * previewLook.second)
        let z = if i == 0 then 1.0 else previewLook.small
        scale g z z
        blob g s now 0.0 0.0 p.b opts
        translate g 0.0 s -- drawn at the same spot so both blink together
        blob g s now 0.0 0.0 p.a opts
        restore g
    save g
    scale g sc sc
    show2 0 (pairAt env b.qi)
    show2 1 (pairAt env (b.qi + 1))
    restore g
