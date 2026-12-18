-- | Pieces the board backgrounds are made of: gradients, clouds, flowers,
-- | bubbles, and the fixed random tables behind the moving layers.
module Jelly.Background.Paint
  ( Theme, hill, pine, round, rv, modN, vgrad, cloud, flower, sprite, cloudSprite, bubbles
  , cloudRs, sodaRs, seaRs, snowRs
  ) where

import Prelude

import Data.Array (length, mapWithIndex, (!!), (..))
import Data.Foldable (for_)
import Data.Int (ceil, floor, toNumber)
import Data.Maybe (Maybe, fromMaybe)
import Data.Number (cos, sin)
import Effect (Effect)
import Jelly.Core (randoms)
import Jelly.Gfx (Ctx, arc, beginPath, circle, closePath, ellipse, fill, fillRect, fillStyle, lineTo, lineWidth, linearFill, moveTo, stamp, stroke, strokeStyle, translate)

-- | A board background: a painting made once, and an optional moving layer
-- | drawn over it each frame.
type Theme =
  { name :: String
  , paint :: Ctx -> Number -> Number -> Number -> Effect Unit
  , anim :: Maybe (Ctx -> Number -> Number -> Number -> Number -> Effect Unit)
  }

-- | A rolling hill: its ridge sits near height y with waves of size amp.
hill :: Ctx -> Number -> Number -> Number -> Number -> Number -> String -> Effect Unit
hill g w h y amp ph col = do
  fillStyle g col
  beginPath g
  moveTo g 0.0 h
  for_ (0 .. 24) \i -> do
    let x = w * toNumber i / 24.0
    lineTo g x (y + amp * sin (ph + toNumber i * 0.28))
  lineTo g w h
  closePath g
  fill g

-- | A fir tree with its tip at (x, y), `sz` tall.
pine :: Ctx -> Number -> Number -> Number -> String -> Effect Unit
pine g x y sz col = do
  fillStyle g "#9a6b3f"
  fillRect g (x - sz * 0.05) (y + sz * 0.75) (sz * 0.1) (sz * 0.25)
  fillStyle g col
  for_ (0 .. 2) \k -> do
    let
      top = y + toNumber k * sz * 0.22
      half = sz * (0.2 + toNumber k * 0.09)
    beginPath g
    moveTo g x top
    lineTo g (x + half) (top + sz * 0.38)
    lineTo g (x - half) (top + sz * 0.38)
    closePath g
    fill g

-- | A round-topped tree with its trunk foot at (x, y).
round :: Ctx -> Number -> Number -> Number -> String -> Effect Unit
round g x y sz col = do
  fillStyle g "#a2724a"
  fillRect g (x - sz * 0.05) (y - sz * 0.5) (sz * 0.1) (sz * 0.5)
  circle g x (y - sz * 0.75) (sz * 0.4) col
  circle g (x - sz * 0.25) (y - sz * 0.55) (sz * 0.28) col
  circle g (x + sz * 0.25) (y - sz * 0.55) (sz * 0.28) col

-- | Pseudo-random value k of a fixed sequence.
rv :: Array Number -> Int -> Number
rv rs k = fromMaybe 0.5 (rs !! k)

modN :: Number -> Number -> Number
modN a b = a - b * toNumber (floor (a / b))

vgrad :: Ctx -> Number -> Number -> Array String -> Effect Unit
vgrad g w h cs = do
  let n = toNumber (length cs - 1)
  linearFill g 0.0 0.0 0.0 h (mapWithIndex (\i c -> { o: toNumber i / n, c }) cs)
  fillRect g 0.0 0.0 w h

cloud :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
cloud g x y s a = do
  fillStyle g ("rgba(255,255,255," <> show a <> ")")
  beginPath g
  ellipse g x y (s * 1.1) (s * 0.45) 0.0
  ellipse g (x - s * 0.45) (y - s * 0.15) (s * 0.5) (s * 0.4) 0.0
  ellipse g (x + s * 0.3) (y - s * 0.3) (s * 0.6) (s * 0.5) 0.0
  fill g

flower :: Ctx -> Number -> Number -> Number -> String -> Effect Unit
flower g x y r c = do
  for_ (0 .. 4) \k -> circle g (x + cos (toNumber k * 1.257) * r) (y + sin (toNumber k * 1.257) * r) (r * 0.75) c
  circle g x y (r * 0.6) "#ffd84a"

-- | A small picture painted once, drawn with its point (ox, oy) at (x, y).
sprite :: String -> Number -> Number -> Number -> Number -> (Ctx -> Effect Unit) -> Ctx -> Number -> Number -> Effect Unit
sprite key w h ox oy paint g x y =
  stamp key (ceil w) (ceil h) (\c -> translate c ox oy *> paint c) g
    (toNumber (floor (x - ox + 0.5))) (toNumber (floor (y - oy + 0.5)))

-- | A drifting cloud, from a picture painted once per size.
cloudSprite :: Ctx -> String -> Number -> Number -> Number -> Effect Unit
cloudSprite g key x y sz =
  sprite key (sz * 2.2 + 4.0) (sz * 1.25 + 4.0) (sz * 1.1 + 2.0) (sz * 0.8 + 2.0) (\c -> cloud c 0.0 0.0 sz 0.85) g x y

-- | Rising bubble rings in colour `col` with line width `lw`.
bubbles :: Ctx -> Number -> Number -> Number -> Number -> Int -> Array Number -> Int -> String -> Number -> Effect Unit
bubbles g w h s t seed rs n col lw = do
  for_ (0 .. (n - 1)) \i -> do
    let
      sp = 0.02 + rv rs (i * 4) * 0.05
      x0 = rv rs (i * 4 + 1) * w
      ph = rv rs (i * 4 + 2) * h
      rad = s * (0.05 + rv rs (i * 4 + 3) * 0.12)
      y = h - modN (t * sp * s / 60.0 + ph) (h + s)
      x = x0 + sin (t / 700.0 + toNumber i) * s * 0.15
      half = rad + lw + 2.0
    sprite ("bub" <> show seed <> "/" <> show i <> "/" <> show s) (half * 2.0) (half * 2.0) half half
      ( \c -> do
          strokeStyle c col
          lineWidth c lw
          beginPath c
          arc c 0.0 0.0 rad 0.0 7.0
          stroke c
      )
      g x y

-- Random tables for the moving layers, made once rather than every frame.
cloudRs :: Array Number
cloudRs = randoms 4 24

sodaRs :: Array Number
sodaRs = randoms 11 (16 * 4)

seaRs :: Array Number
seaRs = randoms 29 (7 * 4)

snowRs :: Array Number
snowRs = randoms 19 160
