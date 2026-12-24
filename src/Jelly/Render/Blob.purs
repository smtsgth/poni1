-- | How a jelly is painted. Each colour has three tones (`Palette`): `l` light for the
-- | highlight, `b` base, `d` dark for the rim; the body is a radial gradient from light
-- | at the upper left to dark at the edge, with a white gloss, a face (two eyes, a mouth,
-- | cheeks; garbage gets crossed eyes) and a squash (`sq`: 1 right after landing, fading
-- | to 0, a damped wobble that is wider when low and narrower when tall).
-- |
-- | Drawing is the costliest part of a frame, so a jelly that is plain (not squashed,
-- | normal size) is painted once into a small picture (`stamp`, keyed by every option that
-- | changes how it looks) and copied. Only squashed, popping or glowing jellies are
-- | painted afresh.
-- |
-- | One jelly: its colours, its face and its squash, cached as a picture when it is still.
module Jelly.Render.Blob (Palette, palette, BlobOpts, opts, blob, blinking) where

import Prelude

import Data.Foldable (for_)
import Data.Int (ceil, floor, toNumber)
import Data.Number (pi, sin)
import Effect (Effect)
import Jelly.Core (garb)
import Jelly.Gfx (Ctx, arc, beginPath, ellipse, fill, fillStyle, lineTo, lineWidth, moveTo, quadTo, radialFill, restore, roundCaps, save, scale, stamp, stroke, strokeStyle, translate)

type Palette = { b :: String, l :: String, d :: String }

palette :: Int -> Palette
palette c = case c of
  0 -> { b: "#ff4f7a", l: "#ffc2d3", d: "#b8164a" }
  1 -> { b: "#45c96d", l: "#c4f5cf", d: "#1d7e3c" }
  2 -> { b: "#3d8bff", l: "#c4dcff", d: "#1a4fb0" }
  3 -> { b: "#ffc21a", l: "#fff0b3", d: "#b07c00" }
  4 -> { b: "#a660ff", l: "#e3cbff", d: "#6a2cc0" }
  _ -> { b: "#c3c6d6", l: "#ffffff", d: "#6f7388" }

-- ---- the look of a jelly ----

-- | A jelly's radius as a share of a cell: a little over half, so that neighbours touch.
radiusShare :: Number
radiusShare = 0.515

-- | A landing jelly wobbles `squashSwings` times as it settles, up to `squashDepth` wider
-- | and narrower.
squashSwings :: Number
squashSwings = 3.0

squashDepth :: Number
squashDepth = 0.28

-- | Room around a jelly in its cached picture: a share of its size plus some pixels.
stampSlack :: Number
stampSlack = 1.06

stampPad :: Int
stampPad = 4

-- | Eyes close for `blinkFor` seconds every `blinkEvery`; the position of a jelly shifts
-- | its moment (by these seconds per pixel), so that neighbours do not blink together.
blinkEvery :: Number
blinkEvery = 4.0

blinkFor :: Number
blinkFor = 0.12

blinkShift :: { x :: Number, y :: Number }
blinkShift = { x: 0.0031, y: 0.0009 }

faceColour :: String
faceColour = "#24122e"

-- | How far the eyes and cheeks sit from the middle (in radii).
eyeSpread :: Number
eyeSpread = 0.27

cheekSpread :: Number
cheekSpread = 0.5

-- | `scale` size (popping shrinks it); `sq` squash from 0 to 1; `glow` white rim for the
-- | piece in hand; `faceOnly` only the face, as the body is drawn by `Render.Pile` for a
-- | joined group; `gloss` the highlight a joined group shows on its upper-left corner;
-- | `noFace` for the landing ghost; `worried` a frown when the stack is near the top.
type BlobOpts =
  { scale :: Number, sq :: Number, glow :: Boolean, faceOnly :: Boolean
  , gloss :: Boolean, noFace :: Boolean, worried :: Boolean
  }

opts :: BlobOpts
opts = { scale: 1.0, sq: 0.0, glow: false, faceOnly: false, gloss: false, noFace: false, worried: false }

-- | Draw one jelly centred at (x, y). Plain resting jellies come from a
-- | picture painted once; squashed, glowing or popping ones are drawn afresh.
blob :: Ctx -> Number -> Number -> Number -> Number -> Int -> BlobOpts -> Effect Unit
blob g s now x y c o =
  if o.sq == 0.0 && (o.scale == 1.0 || o.noFace) then do
    let
      n = ceil (s * o.scale * stampSlack) + stampPad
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
  blink = blinking (now / 1000.0 + x * blinkShift.x + y * blinkShift.y)

-- | Eyes close briefly every `blinkEvery` seconds; `phase` is in seconds.
blinking :: Number -> Boolean
blinking phase = phase - blinkEvery * toNumber (floor (phase / blinkEvery)) < blinkFor

paintBlob :: Ctx -> Number -> Int -> BlobOpts -> Boolean -> Effect Unit
paintBlob g s c o blink = do
  let
    k = palette c
    r = s * radiusShare * o.scale
    tt = 1.0 - o.sq
    w = sin (tt * pi * squashSwings) * o.sq * squashDepth
    sx = 1.0 + w
    sy = 1.0 - w
  save g
  translate g 0.0 (r * (1.0 - sy))
  scale g sx sy
  when (not o.faceOnly) do
    radialFill g (-r * 0.3) (-r * 0.35) (r * 0.1) 0.0 0.0 (r * 1.05)
      [ { o: 0.0, c: k.l }, { o: 0.55, c: k.b }, { o: 1.0, c: k.d } ]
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
    fillStyle g faceColour
    strokeStyle g faceColour
    lineWidth g (r * 0.06)
    roundCaps g
    if c == garb then do
      for_ [ -eyeSpread, eyeSpread ] \ex -> do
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
      for_ [ -eyeSpread, eyeSpread ] \ex -> do
        beginPath g
        ellipse g (ex * r) (-0.02 * r) (r * 0.09) (if blink then r * 0.02 else r * 0.14) 0.0
        fill g
      beginPath g
      if o.worried then arc g 0.0 (r * 0.38) (r * 0.1) 3.6 5.8 else arc g 0.0 (r * 0.2) (r * 0.12) 0.3 2.84
      stroke g
      fillStyle g "rgba(255,90,140,.35)"
      for_ [ -cheekSpread, cheekSpread ] \ex -> do
        beginPath g
        ellipse g (ex * r) (r * 0.2) (r * 0.12) (r * 0.07) 0.0
        fill g
  restore g
