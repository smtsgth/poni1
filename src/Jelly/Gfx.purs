-- | Drawing helpers on top of the `canvas` library (Graphics.Canvas).
-- | `Ctx` is a 2D drawing context; `CanvasEl` the canvas itself. The functions are thin
-- | wrappers (one per canvas call) so that drawing code reads as a list of steps.
-- | `stamp` keeps a small off-screen picture per key, so a shape that is drawn many times
-- | (the same jelly at rest) is painted once and copied afterwards.
-- | Ellipses, rounded rectangles and off-screen caching are built here in PureScript.
module Jelly.Gfx
  ( Ctx
  , CanvasEl
  , Stop
  , getContext
  , fillStyle
  , strokeStyle
  , lineWidth
  , roundCaps
  , flatCaps
  , globalAlpha
  , beginPath
  , closePath
  , moveTo
  , lineTo
  , quadTo
  , arc
  , ellipse
  , roundRect
  , fill
  , stroke
  , save
  , restore
  , translate
  , scale
  , fillRect
  , clearRect
  , linearFill
  , radialFill
  , font
  , fillText
  , strokeText
  , stamp
  , newCanvas
  , snapshot
  , drawCanvas
  , circle
  , oval
  , segment
  , crossLines
  , setSize
  , wholeCircle
  ) where

import Prelude

import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Map as M
import Data.Maybe (Maybe(..))
import Data.Number (pi)
import Effect (Effect)
import FFI.Browser (toDataURL)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Graphics.Canvas (CanvasElement, Context2D, LineCap(..), LineJoin(..), TextAlign(..))
import Graphics.Canvas as G
import Jelly.Look (pictureQuality, stampsMax)
import Unsafe.Coerce (unsafeCoerce)
import Web.DOM.Document (createElement)
import Web.HTML (window)
import Web.HTML.HTMLDocument (toDocument)
import Web.HTML.Window (document)

-- | The 2D drawing context of a canvas: what every drawing call draws on.
type Ctx = Context2D

-- | A canvas element (on the page or off-screen).
type CanvasEl = CanvasElement

-- | One colour of a gradient: `o` its place from 0 (start) to 1 (end), `c` the CSS colour.
type Stop = { o :: Number, c :: String }

-- | The drawing context of a canvas.
getContext :: CanvasEl -> Effect Ctx
getContext = G.getContext2D

-- | Set a canvas to w by h pixels. Setting a size blanks the canvas, so a size that is already
-- | right is left alone.
setSize :: CanvasEl -> Int -> Int -> Effect Unit
setSize cv w h = do
  ow <- G.getCanvasWidth cv
  oh <- G.getCanvasHeight cv
  when (ow /= toNumber w) $ G.setCanvasWidth cv (toNumber w)
  when (oh /= toNumber h) $ G.setCanvasHeight cv (toNumber h)

-- | The colour (CSS text such as "#fff" or "rgba(0,0,0,.5)") used by `fill` and `fillText`.
fillStyle :: Ctx -> String -> Effect Unit
fillStyle = G.setFillStyle

-- | The colour used by `stroke` and `strokeText`.
strokeStyle :: Ctx -> String -> Effect Unit
strokeStyle = G.setStrokeStyle

-- | The thickness of lines drawn by `stroke`, in pixels.
lineWidth :: Ctx -> Number -> Effect Unit
lineWidth = G.setLineWidth

-- | Make line ends and corners round (jelly shapes look soft this way).
roundCaps :: Ctx -> Effect Unit
roundCaps c = do
  G.setLineCap c Round
  G.setLineJoin c RoundJoin

-- | Cut line ends off straight, as they are on a new canvas.
flatCaps :: Ctx -> Effect Unit
flatCaps c = do
  G.setLineCap c Butt
  G.setLineJoin c MiterJoin

-- | How opaque everything drawn next is, from 0 (invisible) to 1.
globalAlpha :: Ctx -> Number -> Effect Unit
globalAlpha = G.setGlobalAlpha

-- | Start a new outline; earlier outlines are forgotten.
beginPath :: Ctx -> Effect Unit
beginPath = G.beginPath

-- | Join the end of the outline back to its start with a straight line.
closePath :: Ctx -> Effect Unit
closePath = G.closePath

-- | Lift the pen and put it at (x, y) without drawing.
moveTo :: Ctx -> Number -> Number -> Effect Unit
moveTo = G.moveTo

-- | Draw a straight line from the pen to (x, y).
lineTo :: Ctx -> Number -> Number -> Effect Unit
lineTo = G.lineTo

-- | Draw a curve from the pen to (x, y), pulled towards the control point (cpx, cpy).
quadTo :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
quadTo c cpx cpy x y = G.quadraticCurveTo c { cpx, cpy, x, y }

-- | Draw a circle arc: centre (x, y), radius, from angle `start` to `end` in radians (a negative
-- | radius is taken as 0).
arc :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
arc c x y r start end = G.arc c { x, y, radius: max 0.0 r, start, end, useCounterClockwise: false }

-- | Ellipse as a unit circle drawn under a scaling transform.
ellipse :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
ellipse c x y rx ry rot = when (rx > 0.0 && ry > 0.0) do
  G.save c
  G.translate c { translateX: x, translateY: y }
  when (rot /= 0.0) $ G.rotate c rot
  G.scale c { scaleX: rx, scaleY: ry }
  G.moveTo c 1.0 0.0
  G.arc c { x: 0.0, y: 0.0, radius: 1.0, start: 0.0, end: 2.0 * pi, useCounterClockwise: false }
  G.restore c

-- | Rounded rectangle path made of four corner arcs.
roundRect :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
roundRect c x y w h r0 = do
  -- clockwise from the upper left: each side, then the corner after it
  G.moveTo c (x + r) y
  G.lineTo c (x + w - r) y
  corner (x + w - r) (y + r) (-pi / 2.0) 0.0
  G.lineTo c (x + w) (y + h - r)
  corner (x + w - r) (y + h - r) 0.0 (pi / 2.0)
  G.lineTo c (x + r) (y + h)
  corner (x + r) (y + h - r) (pi / 2.0) pi
  G.lineTo c x (y + r)
  corner (x + r) (y + r) pi (pi * 1.5)
  G.closePath c
  where
  -- (no rounder than half the shorter side)
  r = max 0.0 (min r0 (min w h / 2.0))
  corner cx cy a b = G.arc c { x: cx, y: cy, radius: r, start: a, end: b, useCounterClockwise: false }

-- | Paint the inside of the current outline with the fill style.
fill :: Ctx -> Effect Unit
fill = G.fill

-- | Draw the current outline with the stroke style and line width.
stroke :: Ctx -> Effect Unit
stroke = G.stroke

-- | Remember the position, scale, colours and alpha, to bring them back with `restore`.
save :: Ctx -> Effect Unit
save = G.save

-- | Go back to what `save` remembered.
restore :: Ctx -> Effect Unit
restore = G.restore

-- | Move the origin by (x, y): later drawing is shifted by that much.
translate :: Ctx -> Number -> Number -> Effect Unit
translate c x y = G.translate c { translateX: x, translateY: y }

-- | Stretch later drawing by x horizontally and y vertically.
scale :: Ctx -> Number -> Number -> Effect Unit
scale c x y = G.scale c { scaleX: x, scaleY: y }

-- | Paint a rectangle: top-left corner (x, y), width and height.
fillRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
fillRect c x y width height = G.fillRect c { x, y, width, height }

-- | Make a rectangle transparent again (erase what was drawn there).
clearRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
clearRect c x y width height = G.clearRect c { x, y, width, height }

-- | Limit a number to the range 0 to 1.
clamp01 :: Number -> Number
clamp01 = max 0.0 <<< min 1.0

-- | Give a gradient its stops and use it as the fill style.
fillWith :: Ctx -> Array Stop -> G.CanvasGradient -> Effect Unit
fillWith c stops g = do
  for_ stops \s -> G.addColorStop g (clamp01 s.o) s.c
  G.setGradientFillStyle c g

-- | Use a straight colour gradient as the fill style: it runs from (x0, y0) to (x1, y1) through
-- | the stops.
linearFill :: Ctx -> Number -> Number -> Number -> Number -> Array Stop -> Effect Unit
linearFill c x0 y0 x1 y1 stops =
  G.createLinearGradient c { x0, y0, x1, y1 } >>= fillWith c stops

-- | Use a round colour gradient as the fill style: from the circle (x0, y0, r0) to the circle
-- | (x1, y1, r1) through the stops.
radialFill :: Ctx -> Number -> Number -> Number -> Number -> Number -> Number -> Array Stop -> Effect Unit
radialFill c x0 y0 r0 x1 y1 r1 stops =
  G.createRadialGradient c { x0, y0, r0, x1, y1, r1 } >>= fillWith c stops

-- | Stroke the two diagonals of the box from (x0, y0) to (x1, y1), as one path.
crossLines :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
crossLines c x0 y0 x1 y1 = do
  beginPath c
  moveTo c x0 y0
  lineTo c x1 y1
  moveTo c x1 y0
  lineTo c x0 y1
  stroke c

-- | Set the font (CSS text such as "20px sans-serif") for text, centred on the x given to `fillText`.
font :: Ctx -> String -> Effect Unit
font c f = do
  G.setFont c f
  G.setTextAlign c AlignCenter

-- | Write text, filled, centred at (x, y).
fillText :: Ctx -> String -> Number -> Number -> Effect Unit
fillText = G.fillText

-- | Write the outline of text, centred at (x, y); drawn before `fillText` it gives an edge.
strokeText :: Ctx -> String -> Number -> Number -> Effect Unit
strokeText = G.strokeText

-- | Any end angle past 2π draws the whole circle.
wholeCircle :: Number
wholeCircle = 7.0

-- | Fill a whole circle of the given colour: centre (x, y), radius.
circle :: Ctx -> Number -> Number -> Number -> String -> Effect Unit
circle c x y r col = do
  fillStyle c col
  beginPath c
  arc c x y r 0.0 wholeCircle
  fill c

-- | Fill an ellipse with the colour in use: centre (x, y), its two radii and its tilt.
oval :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
oval c x y rx ry tilt = do
  beginPath c
  ellipse c x y rx ry tilt
  fill c

-- | Draw a straight line from (x0, y0) to (x1, y1) with the line colour and width in use.
segment :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
segment c x0 y0 x1 y1 = do
  beginPath c
  moveTo c x0 y0
  lineTo c x1 y1
  stroke c

-- | Off-screen canvases painted once per key and size. Sizes change when the
-- | window does, so the store is emptied whenever it grows past `Look.stampsMax`.
cache :: Ref (M.Map String CanvasElement)
cache = unsafePerformEffect (Ref.new M.empty)

-- | A canvas that is not on the page.
newCanvas :: Int -> Int -> Effect CanvasElement
newCanvas w h = do
  doc <- window >>= document
  el <- createElement "canvas" (toDocument doc)
  -- the canvas library has its own type for the same <canvas> element
  let cv = (unsafeCoerce el :: CanvasElement)
  G.setCanvasWidth cv (toNumber w)
  G.setCanvasHeight cv (toNumber h)
  pure cv

-- | Paint a picture off-screen and return it as an image address (a data URL).
snapshot :: Int -> Int -> (Ctx -> Effect Unit) -> Effect String
snapshot w h paint = do
  cv <- painted w h paint
  toDataURL pictureQuality cv

-- | A new canvas with a picture on it.
painted :: Int -> Int -> (Ctx -> Effect Unit) -> Effect CanvasElement
painted w h paint = do
  cv <- newCanvas w h
  ctx <- G.getContext2D cv
  paint ctx
  pure cv

-- | Copy a whole canvas onto another with its top-left corner at (x, y).
drawCanvas :: Ctx -> CanvasElement -> Number -> Number -> Effect Unit
drawCanvas c cv x y = G.drawImage c (G.canvasElementToImageSource cv) x y

-- | The off-screen canvas for a key and size, painted by `paint` the first time and kept.
offscreen :: String -> Int -> Int -> (Ctx -> Effect Unit) -> Effect CanvasElement
offscreen key w h paint = do
  let k = key <> ":" <> show w <> "x" <> show h
  m <- Ref.read cache
  case M.lookup k m of
    Just cv -> pure cv
    Nothing -> do
      -- not painted yet at this size
      cv <- painted w h paint
      Ref.write (M.insert k cv (if M.size m > stampsMax then M.empty else m)) cache
      pure cv

-- | Draw a w×h picture with its top-left corner at (x, y), painting it only the first time.
stamp :: String -> Int -> Int -> (Ctx -> Effect Unit) -> Ctx -> Number -> Number -> Effect Unit
stamp key w h paint c x y = do
  cv <- offscreen key w h paint
  drawCanvas c cv x y
