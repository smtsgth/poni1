-- | Pieces the page backgrounds are made of: gradients, hills, trees, clouds
-- | and flowers.
module Jelly.Background.Paint
  ( Theme, hill, pine, round, rv, vgrad, cloud, flower
  ) where

import Prelude

import Data.Array (length, mapWithIndex, (!!), (..))
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (cos, sin)
import Effect (Effect)
import Jelly.Gfx (Ctx, beginPath, circle, closePath, ellipse, fill, fillRect, fillStyle, lineTo, linearFill, moveTo)

-- | A painting for the page: its name, and how to paint it at width, height and cell size.
type Theme =
  { name :: String
  , paint :: Ctx -> Number -> Number -> Number -> Effect Unit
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

-- | Fill the whole picture with a top-to-bottom gradient through the given colours, evenly spaced.
vgrad :: Ctx -> Number -> Number -> Array String -> Effect Unit
vgrad g w h cs = do
  let n = toNumber (length cs - 1)
  linearFill g 0.0 0.0 0.0 h (mapWithIndex (\i c -> { o: toNumber i / n, c }) cs)
  fillRect g 0.0 0.0 w h

-- | A white cloud (three overlapping ellipses) centred near (x, y), `s` wide, with opacity `a`.
cloud :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
cloud g x y s a = do
  fillStyle g ("rgba(255,255,255," <> show a <> ")")
  beginPath g
  ellipse g x y (s * 1.1) (s * 0.45) 0.0
  ellipse g (x - s * 0.45) (y - s * 0.15) (s * 0.5) (s * 0.4) 0.0
  ellipse g (x + s * 0.3) (y - s * 0.3) (s * 0.6) (s * 0.5) 0.0
  fill g

-- | A five-petal flower with petals of colour `c` and a yellow middle, `r` the petal distance.
flower :: Ctx -> Number -> Number -> Number -> String -> Effect Unit
flower g x y r c = do
  for_ (0 .. 4) \k -> circle g (x + cos (toNumber k * 1.257) * r) (y + sin (toNumber k * 1.257) * r) (r * 0.75) c
  circle g x y (r * 0.6) "#ffd84a"
