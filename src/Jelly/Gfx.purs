-- | Drawing helpers on top of the `canvas` library (Graphics.Canvas).
-- | `Ctx` is a 2D drawing context; `CanvasEl` the canvas itself. The functions are thin
-- | wrappers (one per canvas call) so that drawing code reads as a list of steps.
-- | `cached` and `stamp` keep a small off-screen picture per key, so a shape that is drawn
-- | many times (the same jelly at rest) is painted once and copied afterwards.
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
  , cached
  , stamp
  , newCanvas
  , snapshot
  , drawCanvas
  , circle
  , setSize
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
import Unsafe.Coerce (unsafeCoerce)
import Web.DOM.Document (createElement)
import Web.HTML (window)
import Web.HTML.HTMLDocument (toDocument)
import Web.HTML.Window (document)

type Ctx = Context2D

type CanvasEl = CanvasElement

type Stop = { o :: Number, c :: String }

getContext :: CanvasEl -> Effect Ctx
getContext = G.getContext2D

setSize :: CanvasEl -> Int -> Int -> Effect Unit
setSize cv w h = do
  ow <- G.getCanvasWidth cv
  oh <- G.getCanvasHeight cv
  when (ow /= toNumber w) $ G.setCanvasWidth cv (toNumber w)
  when (oh /= toNumber h) $ G.setCanvasHeight cv (toNumber h)

fillStyle :: Ctx -> String -> Effect Unit
fillStyle = G.setFillStyle

strokeStyle :: Ctx -> String -> Effect Unit
strokeStyle = G.setStrokeStyle

lineWidth :: Ctx -> Number -> Effect Unit
lineWidth = G.setLineWidth

roundCaps :: Ctx -> Effect Unit
roundCaps c = do
  G.setLineCap c Round
  G.setLineJoin c RoundJoin

globalAlpha :: Ctx -> Number -> Effect Unit
globalAlpha = G.setGlobalAlpha

beginPath :: Ctx -> Effect Unit
beginPath = G.beginPath

closePath :: Ctx -> Effect Unit
closePath = G.closePath

moveTo :: Ctx -> Number -> Number -> Effect Unit
moveTo = G.moveTo

lineTo :: Ctx -> Number -> Number -> Effect Unit
lineTo = G.lineTo

quadTo :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
quadTo c cpx cpy x y = G.quadraticCurveTo c { cpx, cpy, x, y }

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
  let r = max 0.0 (min r0 (min w h / 2.0))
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
  corner cx cy a b = G.arc c { x: cx, y: cy, radius: max 0.0 (min r0 (min w h / 2.0)), start: a, end: b, useCounterClockwise: false }

fill :: Ctx -> Effect Unit
fill = G.fill

stroke :: Ctx -> Effect Unit
stroke = G.stroke

save :: Ctx -> Effect Unit
save = G.save

restore :: Ctx -> Effect Unit
restore = G.restore

translate :: Ctx -> Number -> Number -> Effect Unit
translate c x y = G.translate c { translateX: x, translateY: y }

scale :: Ctx -> Number -> Number -> Effect Unit
scale c x y = G.scale c { scaleX: x, scaleY: y }

fillRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
fillRect c x y width height = G.fillRect c { x, y, width, height }

clearRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
clearRect c x y width height = G.clearRect c { x, y, width, height }

clamp01 :: Number -> Number
clamp01 = max 0.0 <<< min 1.0

linearFill :: Ctx -> Number -> Number -> Number -> Number -> Array Stop -> Effect Unit
linearFill c x0 y0 x1 y1 stops = do
  g <- G.createLinearGradient c { x0, y0, x1, y1 }
  for_ stops \s -> G.addColorStop g (clamp01 s.o) s.c
  G.setGradientFillStyle c g

radialFill :: Ctx -> Number -> Number -> Number -> Number -> Number -> Number -> Array Stop -> Effect Unit
radialFill c x0 y0 r0 x1 y1 r1 stops = do
  g <- G.createRadialGradient c { x0, y0, r0, x1, y1, r1 }
  for_ stops \s -> G.addColorStop g (clamp01 s.o) s.c
  G.setGradientFillStyle c g

font :: Ctx -> String -> Effect Unit
font c f = do
  G.setFont c f
  G.setTextAlign c AlignCenter

fillText :: Ctx -> String -> Number -> Number -> Effect Unit
fillText = G.fillText

strokeText :: Ctx -> String -> Number -> Number -> Effect Unit
strokeText = G.strokeText

circle :: Ctx -> Number -> Number -> Number -> String -> Effect Unit
circle c x y r col = do
  fillStyle c col
  beginPath c
  arc c x y r 0.0 7.0
  fill c

-- | Off-screen canvases painted once per key and size. Sizes change when the
-- | window does, so the store is emptied whenever it grows large.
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
  cv <- newCanvas w h
  ctx <- G.getContext2D cv
  paint ctx
  toDataURL cv

-- | Copy a whole canvas onto another with its top-left corner at (x, y).
drawCanvas :: Ctx -> CanvasElement -> Number -> Number -> Effect Unit
drawCanvas c cv x y = G.drawImage c (G.canvasElementToImageSource cv) x y

offscreen :: String -> Int -> Int -> (Ctx -> Effect Unit) -> Effect CanvasElement
offscreen key w h paint = do
  let k = key <> ":" <> show w <> "x" <> show h
  m <- Ref.read cache
  case M.lookup k m of
    Just cv -> pure cv
    Nothing -> do
      cv <- newCanvas w h
      ctx <- G.getContext2D cv
      paint ctx
      Ref.write (M.insert k cv (if M.size m > 400 then M.empty else m)) cache
      pure cv

-- | Draw a w×h picture at the top-left corner, painting it only the first time.
cached :: String -> Int -> Int -> (Ctx -> Effect Unit) -> Ctx -> Effect Unit
cached key w h paint c = stamp key w h paint c 0.0 0.0

-- | Draw a w×h picture with its top-left corner at (x, y), painting it only the first time.
stamp :: String -> Int -> Int -> (Ctx -> Effect Unit) -> Ctx -> Number -> Number -> Effect Unit
stamp key w h paint c x y = do
  cv <- offscreen key w h paint
  drawCanvas c cv x y
