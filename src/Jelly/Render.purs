-- | Drawing of boards, jellies and the next-pair preview.
module Jelly.Render (Layers, drawBoard, drawNext, nextKey) where

import Prelude

import Control.Monad.ST (run, while)
import Control.Monad.ST.Ref as STRef
import Data.Array (foldl, length, replicate, snoc, (!!), (..))
import Data.Array.ST as STA
import Data.Foldable (for_)
import Data.Int (ceil, floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number (pi, sin)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Data.String.CodeUnits (charAt, fromCharArray)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Gfx (CanvasEl, Ctx, arc, beginPath, circle, clearRect, closePath, drawCanvas, fill, fillStyle, fillText, font, globalAlpha, lineTo, lineWidth, linearFill, moveTo, quadTo, radialFill, restore, roundCaps, roundRect, save, scale, stamp, stroke, strokeStyle, strokeText, translate, ellipse)
import Jelly.Background as BG
import Jelly.Core (Board, Cell, Grid, Pair, Phase(..), cellAt, cols, dirs, garb, ix, rows)
import Jelly.Logic (Env, childOf, grounded, pairAt, speed)

-- | Extra canvases behind and for one board, and what each one shows now.
-- | `bg` lies under the board on the page; `pile` is off-screen.
type Layers =
  { bg :: Ctx
  , pile :: Ctx
  , pileEl :: CanvasEl
  , keys :: Ref { bg :: String, pile :: String }
  }

type Palette = { b :: String, l :: String, d :: String }

palette :: Int -> Palette
palette c = case c of
  0 -> { b: "#ff4f7a", l: "#ffc2d3", d: "#b8164a" }
  1 -> { b: "#45c96d", l: "#c4f5cf", d: "#1d7e3c" }
  2 -> { b: "#3d8bff", l: "#c4dcff", d: "#1a4fb0" }
  3 -> { b: "#ffc21a", l: "#fff0b3", d: "#b07c00" }
  4 -> { b: "#a660ff", l: "#e3cbff", d: "#6a2cc0" }
  _ -> { b: "#c3c6d6", l: "#ffffff", d: "#6f7388" }

type BlobOpts =
  { scale :: Number, sq :: Number, glow :: Boolean, flash :: Boolean, faceOnly :: Boolean
  , gloss :: Boolean, noFace :: Boolean, worried :: Boolean
  }

opts :: BlobOpts
opts = { scale: 1.0, sq: 0.0, glow: false, flash: false, faceOnly: false, gloss: false, noFace: false, worried: false }

-- | Draw one jelly centred at (x, y). Plain resting jellies come from a
-- | picture painted once; squashed, glowing or popping ones are drawn afresh.
blob :: Ctx -> Number -> Number -> Number -> Number -> Int -> BlobOpts -> Effect Unit
blob g s now x y c o =
  if o.sq == 0.0 && not o.flash && (o.scale == 1.0 || o.noFace) then do
    let
      n = ceil (s * o.scale * 1.06) + 4
      half = toNumber n / 2.0
      key = "blob" <> show c <> "/" <> show s <> "/" <> show o.scale <> "/" <> show blink
        <> show o.worried <> show o.faceOnly <> show o.gloss <> show o.noFace <> show o.glow
    stamp key n n (\sg -> translate sg half half *> paintBlob sg s c o blink) g
      (toNumber (floor (x - half + 0.5))) (toNumber (floor (y - half + 0.5)))
  else do
    save g
    translate g x y
    paintBlob g s c o blink
    restore g
  where
  blink = blinking (now / 1000.0 + x * 0.0031 + y * 0.0009)

-- | Eyes close briefly every four seconds; `phase` is in seconds.
blinking :: Number -> Boolean
blinking phase = phase - 4.0 * toNumber (floor (phase / 4.0)) < 0.12

paintBlob :: Ctx -> Number -> Int -> BlobOpts -> Boolean -> Effect Unit
paintBlob g s c o blink = do
  let
    k = palette c
    r = s * 0.495 * o.scale
    tt = 1.0 - o.sq
    w = sin (tt * pi * 3.0) * o.sq * 0.28
    sx = 1.0 + w
    sy = 1.0 - w
  save g
  translate g 0.0 (r * (1.0 - sy))
  scale g sx sy
  when (not o.faceOnly) do
    radialFill g (-r * 0.3) (-r * 0.35) (r * 0.1) 0.0 0.0 (r * 1.05)
      [ { o: 0.0, c: if o.flash then "#fff" else k.l }, { o: 0.55, c: if o.flash then "#fff" else k.b }, { o: 1.0, c: k.d } ]
    beginPath g
    ellipse g 0.0 0.0 r (r * 0.96) 0.0
    fill g
    -- the piece being moved gets a white rim
    when o.glow do
      strokeStyle g "rgba(255,255,255,.9)"
      lineWidth g (s * 0.05)
      stroke g
  when (not o.faceOnly || o.gloss) do
    fillStyle g "rgba(255,255,255,.75)"
    beginPath g
    ellipse g (-r * 0.38) (-r * 0.45) (r * 0.22) (r * 0.13) (-0.6)
    fill g
  when (not o.noFace) do
    fillStyle g "#24122e"
    strokeStyle g "#24122e"
    lineWidth g (r * 0.06)
    roundCaps g
    if c == garb then do
      for_ [ -0.27, 0.27 ] \ex -> do
        beginPath g
        moveTo g (ex * r - r * 0.1) (-r * 0.08)
        lineTo g (ex * r + r * 0.1) (r * 0.04)
        moveTo g (ex * r + r * 0.1) (-r * 0.08)
        lineTo g (ex * r - r * 0.1) (r * 0.04)
        stroke g
      beginPath g
      moveTo g (-r * 0.15) (r * 0.32)
      quadTo g (-r * 0.07) (r * 0.24) 0.0 (r * 0.32)
      quadTo g (r * 0.07) (r * 0.4) (r * 0.15) (r * 0.32)
      stroke g
    else do
      for_ [ -0.27, 0.27 ] \ex -> do
        beginPath g
        ellipse g (ex * r) (-0.02 * r) (r * 0.09) (if blink then r * 0.02 else r * 0.14) 0.0
        fill g
      beginPath g
      if o.worried then arc g 0.0 (r * 0.38) (r * 0.1) 3.6 5.8 else arc g 0.0 (r * 0.2) (r * 0.12) 0.3 2.84
      stroke g
      fillStyle g "rgba(255,90,140,.35)"
      for_ [ -0.5, 0.5 ] \ex -> do
        beginPath g
        ellipse g (ex * r) (r * 0.2) (r * 0.12) (r * 0.07) 0.0
        fill g
  restore g

-- | A cell can join its neighbours when it is resting, visible and not garbage.
joinable :: Grid -> Int -> Int -> Maybe Cell
joinable grid x y = case cellAt grid x y of
  Just c | y >= 1 && c.oy == 0.0 && not c.pop && c.c /= garb -> Just c
  _ -> Nothing

linked :: Grid -> Int -> Int -> Int -> Int -> Boolean
linked grid x y dx dy = case joinable grid x y, joinable grid (x + dx) (y + dy) of
  Just a, Just b -> a.c == b.c
  _, _ -> false

-- | Connected components of linked cells: component id per cell index and the member lists.
components :: Grid -> { comp :: Array Int, groups :: Array (Array Int) }
components grid = run do
  comp <- STA.unsafeThaw (replicate (cols * rows) (-1))
  groups <- STRef.new []
  for_ (1 .. (rows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> do
    cur <- STA.peek (ix x y) comp
    when (cur == Just (-1) && isJust (joinable grid x y)) do
      gid <- map length (STRef.read groups)
      _ <- STA.poke (ix x y) gid comp
      stack <- STA.unsafeThaw [ ix x y ]
      members <- STRef.new []
      while (map (_ > 0) (STA.length stack)) do
        mi <- STA.pop stack
        case mi of
          Nothing -> pure unit
          Just i -> do
            _ <- STRef.modify (_ `snoc` i) members
            let px = i `mod` cols
            let py = i / cols
            for_ dirs \(Tuple dx dy) -> do
              let qx = px + dx
              let qy = py + dy
              when (qx >= 0 && qx < cols && qy >= 0 && qy < rows && linked grid px py dx dy) do
                q <- STA.peek (ix qx qy) comp
                when (q == Just (-1)) do
                  _ <- STA.poke (ix qx qy) gid comp
                  void $ STA.push (ix qx qy) stack
      ms <- STRef.read members
      void $ STRef.modify (_ `snoc` ms) groups
  c <- STA.unsafeFreeze comp
  gs <- STRef.read groups
  pure { comp: c, groups: gs }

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
pileKey s grid = show s <> fromCharArray (map key (0 .. (cols * rows - 1)))
  where
  key i = case joinable grid (i `mod` cols) (i / cols) of
    Just c -> fromMaybe '?' (charAt c.c "0123456789")
    Nothing -> '.'

-- | Bodies of joined jellies, with the pinched necks between them.
drawBodies :: Ctx -> Number -> Grid -> Array (Array Int) -> Effect Unit
drawBodies g s grid groups =
  for_ groups \members -> when (length members > 1) do
    let
      first = fromMaybe 0 (members !! 0)
      k = palette (fromMaybe 0 (map _.c (cellAt grid (first `mod` cols) (first / cols))))
      ys = map (\i -> toNumber (i / cols)) members
      top = (foldl min 99.0 ys - 1.0) * s
      bot = foldl max 0.0 ys * s
      span = bot - top
    fillStyle g k.d
    for_ members \i -> shape g s grid (i `mod` cols) (i / cols) (s * 0.035)
    linearFill g 0.0 top 0.0 bot
      [ { o: 0.0, c: k.l }, { o: min 0.45 (s * 0.45 / span), c: k.b }, { o: max 0.55 (1.0 - s * 0.35 / span), c: k.b }, { o: 1.0, c: k.d } ]
    for_ members \i -> shape g s grid (i `mod` cols) (i / cols) 0.0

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
          t = popT / 520.0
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
  drawCells layers g s now b.grid (if b.phase == Pop then b.popT else 0.0) (isJust (cellAt b.grid 2 2) || isJust (cellAt b.grid 2 3))
  case b.cur of
    Just cur | b.phase == Fall -> do
      let
        Tuple cx cy = childOf cur
        land x = landRow b.grid x
        ghost = opts { noFace = true, scale = 0.55 }
        px = (toNumber cur.x + 0.5) * s
      globalAlpha g 0.3
      if cur.x == cx then do
        let
          ly = toNumber (land cur.x)
          topIsA = cur.r == 0
        blob g s now px ((ly - 0.5) * s) (if topIsA then cur.a else cur.b) ghost
        blob g s now px ((ly - 1.5) * s) (if topIsA then cur.b else cur.a) ghost
      else do
        blob g s now px ((toNumber (land cur.x) - 0.5) * s) cur.a ghost
        blob g s now ((toNumber cx + 0.5) * s) ((toNumber (land cx) - 0.5) * s) cur.b ghost
      globalAlpha g 1.0
      let
        f = if grounded b then 0.0 else min 1.0 (b.acc / speed env b)
        wob = sin (now / 180.0) * 0.04
      blob g s now ((toNumber cx + 0.5) * s) ((toNumber cy + f - 0.5) * s) cur.b opts { sq = max 0.0 wob }
      blob g s now px ((toNumber cur.y + f - 0.5) * s) cur.a opts { glow = true }
    _ -> pure unit
  for_ b.parts \p -> do
    globalAlpha g (max 0.0 p.l)
    circle g (p.x * s) (p.y * s) (p.r * s * p.l) (palette p.c).b
  globalAlpha g 1.0
  font g (show (floor (s * 0.53)) <> "px \"Mochiy Pop One\",sans-serif")
  for_ b.texts \t -> do
    let
      k = t.t / 1100.0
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
  where
  landRow grid x = go (-1)
    where
    go y = if y + 1 < rows && not (isJust (cellAt grid x (y + 1))) then go (y + 1) else y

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
