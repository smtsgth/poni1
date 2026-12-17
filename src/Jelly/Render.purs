-- | Drawing of boards, jellies and the next-pair preview.
module Jelly.Render (Layers, drawBoard, drawNext, nextKey) where

import Prelude

import Data.Array (foldl, length, replicate, (!!), (..))
import Data.Array.ST as STA
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number (sin)
import Data.String.CodeUnits (charAt, fromCharArray)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Gfx (CanvasEl, Ctx, arc, beginPath, circle, clearRect, closePath, drawCanvas, fill, fillStyle, fillText, font, globalAlpha, lineTo, lineWidth, linearFill, moveTo, quadTo, restore, roundCaps, roundRect, save, scale, stroke, strokeStyle, strokeText, translate)
import Jelly.Background as BG
import Jelly.Core (Board, Cell, Grid, Pair, Phase(..), allCells, cellAt, cellIx, colOf, cols, garb, ix, popMs, regions, rowOf, rows)
import Jelly.Effects (textMs)
import Jelly.Logic (Env, childOf, fallOffset, ghostCells, inDanger, pairAt)
import Jelly.Render.Blob (blinking, blob, opts, palette)

-- | Extra canvases behind and for one board, and what each one shows now.
-- | `bg` lies under the board on the page; `pile` is off-screen.
type Layers =
  { bg :: Ctx
  , pile :: Ctx
  , pileEl :: CanvasEl
  , keys :: Ref { bg :: String, pile :: String }
  }

-- | A cell can join its neighbours when it is resting, visible and not garbage.
joinable :: Grid -> Int -> Int -> Maybe Cell
joinable grid x y = case cellAt grid x y of
  Just c | y >= 1 && c.oy == 0.0 && not c.pop && c.c /= garb -> Just c
  _ -> Nothing

linked :: Grid -> Int -> Int -> Int -> Int -> Boolean
linked grid x y dx dy = case joinable grid x y, joinable grid (x + dx) (y + dy) of
  Just a, Just b -> a.c == b.c
  _, _ -> false

-- | Groups of linked cells, and the group number of every cell (-1 for none).
components :: Grid -> { comp :: Array Int, groups :: Array (Array Int) }
components grid = { comp, groups }
  where
  groups = regions 1 (\x y -> isJust (joinable grid x y)) (\x y qx qy -> linked grid x y (qx - x) (qy - y))
  comp = STA.run do
    arr <- STA.unsafeThaw (replicate (cols * rows) (-1))
    forWithIndex_ groups \gid members -> for_ members \i -> STA.poke i gid arr
    pure arr

-- | One jelly's body plus the pinched necks towards linked neighbours.
shape :: Ctx -> Number -> Grid -> Int -> Int -> Number -> Effect Unit
shape g s grid x y e = do
  let
    m = s * 0.005
    rr = s * 0.44
    h0 = s * 0.42
    hw = s * 0.32
    fx = toNumber x
    fy = toNumber y
    x0 = fx * s + m - e
    y0 = (fy - 1.0) * s + m - e
    w = s - 2.0 * (m - e)
    cx = (fx + 0.5) * s
    cy = (fy - 0.5) * s
    a0 = h0 + e
    c = 2.0 * (hw + e) - a0
    l2 = s * 0.42
  beginPath g
  roundRect g x0 y0 w w (rr + e)
  fill g
  when (linked grid x y 1 0) do
    let bx = (fx + 1.0) * s
    beginPath g
    moveTo g (bx - l2) (cy - a0)
    quadTo g bx (cy - c) (bx + l2) (cy - a0)
    lineTo g (bx + l2) (cy + a0)
    quadTo g bx (cy + c) (bx - l2) (cy + a0)
    closePath g
    fill g
  when (linked grid x y 0 1) do
    let by = fy * s
    beginPath g
    moveTo g (cx - a0) (by - l2)
    quadTo g (cx - c) by (cx - a0) (by + l2)
    lineTo g (cx + a0) (by + l2)
    quadTo g (cx + c) by (cx + a0) (by - l2)
    closePath g
    fill g
  when (linked grid x y 1 0 && linked grid x y 0 1 && linked grid (x + 1) y 0 1 && linked grid x (y + 1) 1 0) do
    beginPath g
    arc g ((fx + 1.0) * s) (fy * s) (s * 0.3 + e) 0.0 7.0
    fill g

-- | Which resting jellies can join, and their colours: the joined bodies depend only on this.
pileKey :: Number -> Grid -> String
pileKey s grid = show s <> fromCharArray (map key allCells)
  where
  key i = case joinable grid (colOf i) (rowOf i) of
    Just c -> fromMaybe '?' (charAt c.c "0123456789")
    Nothing -> '.'

-- | Bodies of joined jellies, with the pinched necks between them.
drawBodies :: Ctx -> Number -> Grid -> Array (Array Int) -> Effect Unit
drawBodies g s grid groups =
  for_ groups \members -> when (length members > 1) do
    let
      first = fromMaybe 0 (members !! 0)
      k = palette (fromMaybe 0 (map _.c (cellIx grid first)))
      ys = map (toNumber <<< rowOf) members
      top = (foldl min 99.0 ys - 1.0) * s
      bot = foldl max 0.0 ys * s
      span = bot - top
    fillStyle g k.d
    for_ members \i -> shape g s grid (colOf i) (rowOf i) (s * 0.035)
    linearFill g 0.0 top 0.0 bot
      [ { o: 0.0, c: k.l }, { o: min 0.45 (s * 0.45 / span), c: k.b }, { o: max 0.55 (1.0 - s * 0.35 / span), c: k.b }, { o: 1.0, c: k.d } ]
    for_ members \i -> shape g s grid (colOf i) (rowOf i) 0.0

drawCells :: Layers -> Ctx -> Number -> Number -> Grid -> Number -> Boolean -> Effect Unit
drawCells layers g s now grid popT danger = do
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
          t = popT / popMs
          popped =
            if c.pop then
              opts
                { flash = floor (t * 10.0) `mod` 2 == 0 && t < 0.6
                , scale = if t < 0.6 then 1.0 + 0.08 * sin (t * 30.0) else max 0.0 (1.0 - (t - 0.6) / 0.4) * 1.15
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

-- | Draw a board on `g`; its background goes on the layer underneath, and
-- | is painted again only when it moves or changes.
drawBoard :: Layers -> Ctx -> Number -> Int -> Number -> Env -> Board -> Effect Unit
drawBoard layers g s theme now env b = do
  let
    w = toNumber cols * s
    h = 12.0 * s
    bgKey = show theme <> "/" <> show s <> (if BG.animated theme then "/" <> show now else "")
  keys <- Ref.read layers.keys
  when (keys.bg /= bgKey) do
    BG.draw layers.bg theme w h s now boardMarks
    Ref.write keys { bg = bgKey } layers.keys
  clearRect g 0.0 0.0 w h
  drawCells layers g s now b.grid (if b.phase == Pop then b.popT else 0.0) (inDanger b)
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

-- | Sparks left by popped jellies.
drawParticles :: Ctx -> Number -> Board -> Effect Unit
drawParticles g s b = do
  for_ b.parts \p -> do
    globalAlpha g (max 0.0 p.l)
    circle g (p.x * s) (p.y * s) (p.r * s * p.l) (palette p.c).b
  globalAlpha g 1.0

-- | Chain words that pop up and fade, kept inside the board's width `w`.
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

-- | Grid dots and the cross over the spawn column, painted into the cached background.
boardMarks :: Ctx -> Number -> Effect Unit
boardMarks g s = do
  fillStyle g "rgba(40,30,90,.1)"
  for_ (0 .. 11) \y -> for_ (0 .. (cols - 1)) \x -> do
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
