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
-- | Sizes are in pixels: `s` is the width of one cell, the board is 6 cells wide, 12 high.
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
import Jelly.Gfx (CanvasEl, Ctx, arc, beginPath, circle, clearRect, drawCanvas, fill, fillStyle, fillText, font, globalAlpha, lineTo, lineWidth, moveTo, restore, roundCaps, save, scale, stroke, strokeStyle, strokeText, translate)
import Jelly.Core (Board, Grid, Pair, Phase(..), cellAt, cols, ix, rows)
import Jelly.Effects (textMs)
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
    clearRect layers.pile 0.0 0.0 (toNumber cols * s) (12.0 * s)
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
                { scale = if t < 0.6 then 1.0 + 0.08 * sin (t * 30.0) else max 0.0 (1.0 - (t - 0.6) / 0.4) * 1.15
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
    h = 12.0 * s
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
      ghost = opts { noFace = true, scale = 0.55 }
      f = fallOffset env b
      wob = sin (now / 180.0) * 0.04
    globalAlpha g 0.3
    for_ (ghostCells b) \p -> blob g s now (px p.x) (py (toNumber p.y)) p.c ghost
    globalAlpha g 1.0
    blob g s now (px cx) (py (toNumber cy + f)) cur.b opts { sq = max 0.0 wob }
    blob g s now (px cur.x) (py (toNumber cur.y + f)) cur.a opts { glow = true }
  _ -> pure unit

-- | Lights flying off (kind `k`: 0 orb with a glow and a streak, 1 spinning star, 2 ring;
-- | `l` is how much life is left, from 1 to 0, and `d` a delay before it appears) popped jellies: orbs with trails, stars and rings.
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
    case p.k of
      0 -> do
        -- soft glow, a streak behind, then a bright head
        globalAlpha g (a * 0.3)
        circle g x y (r * 2.2) k.b
        globalAlpha g (a * 0.8)
        strokeStyle g k.b
        lineWidth g (r * 1.4 * a)
        beginPath g
        moveTo g (x - p.vx * 9.0 * s) (y - p.vy * 9.0 * s)
        lineTo g x y
        stroke g
        globalAlpha g a
        circle g x y (r * 0.9 * a) "#fff"
      1 -> do
        -- a four-point star turning slowly
        let
          turn = (1.0 - p.l) * 3.0
          arm = r * 2.4 * a
          ray ang = do
            beginPath g
            moveTo g (x - cos ang * arm) (y - sin ang * arm)
            lineTo g (x + cos ang * arm) (y + sin ang * arm)
            stroke g
        globalAlpha g a
        strokeStyle g k.l
        lineWidth g (r * 0.5)
        ray turn
        ray (turn + 1.5708)
        circle g x y (r * 0.6) "#fff"
      _ -> do
        globalAlpha g (a * 0.8)
        strokeStyle g k.l
        lineWidth g (s * 0.07 * a)
        beginPath g
        arc g x y r 0.0 6.2832
        stroke g
  globalAlpha g 1.0

-- | Chain words that pop up and fade, kept inside the board's width `w`. A word grows to
-- | 120% in its first 15% of life, settles to 100%, drifts up and fades out in the last 30%.
drawTexts :: Ctx -> Number -> Number -> Board -> Effect Unit
drawTexts g s w b = do
  font g (show (floor (s * 0.53)) <> "px \"Mochiy Pop One\",sans-serif")
  for_ b.texts \t -> do
    let
      k = t.t / textMs
      sc = if k < 0.15 then k / 0.15 * 1.2 else 1.2 - 0.2 * min 1.0 ((k - 0.15) / 0.2)
    save g
    globalAlpha g (1.0 - max 0.0 ((k - 0.7) / 0.3))
    translate g (min (max (t.x * s) (s * 1.7)) (w - s * 1.7)) (t.y * s - k * s * 0.7)
    scale g sc sc
    lineWidth g (s * 0.12)
    strokeStyle g "#1b2142"
    strokeText g t.s 0.0 0.0
    fillStyle g "#ffd23f"
    fillText g t.s 0.0 0.0
    restore g

-- | Grid dots (if `dots`) and the cross over the spawn column, painted into the cached background.
boardMarks :: Boolean -> Ctx -> Number -> Effect Unit
boardMarks dots g s = do
  fillStyle g "rgba(40,30,90,.1)"
  when dots $ for_ (0 .. 11) \y -> for_ (0 .. (cols - 1)) \x -> do
    beginPath g
    arc g ((toNumber x + 0.5) * s) ((toNumber y + 0.5) * s) (s * 0.05) 0.0 7.0
    fill g
  strokeStyle g "rgba(255,93,143,.7)"
  lineWidth g (s * 0.07)
  roundCaps g
  let
    mx = 2.5 * s
    my = 0.5 * s
    q = s * 0.18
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
      s = 120.0
      sc = w / (s * 1.3)
      show2 :: Int -> Pair -> Effect Unit
      show2 i p = do
        save g
        translate g (s * 0.65) (if i == 0 then s * 0.6 else s * 2.55)
        let z = if i == 0 then 1.0 else 0.62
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
