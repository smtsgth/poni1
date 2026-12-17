-- | Ten bright board backgrounds: a cached painting plus an optional animated layer.
module Jelly.Background (names, animated, draw) where

import Prelude

import Data.Array (length, mapWithIndex, (!!), (..))
import Data.Foldable (for_)
import Data.Int (ceil, floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number (cos, sin)
import Effect (Effect)
import Jelly.Gfx (Ctx, beginPath, cached, circle, ellipse, fill, fillRect, fillStyle, lineTo, lineWidth, linearFill, moveTo, quadTo, roundCaps, roundRect, stamp, stroke, strokeStyle, translate, arc)
import Jelly.Core (randoms)

type Theme =
  { name :: String
  , paint :: Ctx -> Number -> Number -> Number -> Effect Unit
  , anim :: Maybe (Ctx -> Number -> Number -> Number -> Number -> Effect Unit)
  }

names :: Array String
names = map _.name themes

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

themes :: Array Theme
themes =
  [ { name: "あおぞら"
    , paint: \g w h s -> do
        vgrad g w h [ "#6cc4ff", "#a8dcff", "#e2f4ff" ]
        circle g (w * 0.82) (h * 0.08) (s * 0.9) "rgba(255,250,200,.55)"
        circle g (w * 0.82) (h * 0.08) (s * 0.55) "#fff6b8"
    , anim: Just \g w h s t -> do
        let rs = cloudRs
        for_ (0 .. 3) \i -> do
          let
            sp = 0.004 + rv rs (i * 4) * 0.006
            y = h * (0.12 + rv rs (i * 4 + 1) * 0.8)
            sz = s * (0.6 + rv rs (i * 4 + 2) * 0.7)
            x = modN (t * sp * s / 60.0 + rv rs (i * 4 + 3) * w * 2.0) (w + sz * 4.0) - sz * 2.0
          cloudSprite g ("cloud" <> show i <> "/" <> show s) x y sz
    }
  , { name: "ソーダ"
    , paint: \g w h s -> do
        vgrad g w h [ "#e4fbfb", "#aeeef2", "#74d6e4" ]
        fillStyle g "rgba(255,255,255,.5)"
        fillRect g 0.0 0.0 w (s * 0.3)
    , anim: Just \g w h s t -> do
        bubbles g w h s t 11 sodaRs 16 "rgba(255,255,255,.9)" (s * 0.03)
    }
  , { name: "いちごミルク"
    , paint: \g w h s -> do
        fillStyle g "#ffe3ec"
        fillRect g 0.0 0.0 w h
        let ny = floor (h / (s * 0.5)) + 2
        let nx = floor (w / s) + 2
        for_ (0 .. ny) \y -> for_ (0 .. nx) \x ->
          circle g ((toNumber x + (if y `mod` 2 == 1 then 0.5 else 0.0)) * s) (toNumber y * s * 0.5) (s * 0.1) "#ffc6d8"
    , anim: Nothing
    }
  , { name: "メロン"
    , paint: \g w h s -> do
        vgrad g w h [ "#e9f9d6", "#cdeeb0", "#b4e294" ]
        strokeStyle g "rgba(255,255,255,.75)"
        lineWidth g (s * 0.04)
        roundCaps g
        let rs = randoms 5 (18 * 14)
        for_ (0 .. 17) \i -> do
          let base = i * 14
          beginPath g
          let x0 = rv rs base * w
          let y0 = rv rs (base + 1) * h
          moveTo g x0 y0
          let
            go k x y = when (k < 6) do
              let x' = x + (rv rs (base + 2 + k * 2) - 0.5) * s * 1.6
              let y' = y + (rv rs (base + 3 + k * 2) - 0.5) * s * 1.6
              lineTo g x' y'
              go (k + 1) x' y'
          go 0 x0 y0
          stroke g
    , anim: Nothing
    }
  , { name: "ビスケット"
    , paint: \g w h s -> do
        fillStyle g "#f3d9a8"
        fillRect g 0.0 0.0 w h
        let b = s * 1.5
        let rs = randoms 9 600
        for_ (0 .. floor (h / b)) \yi -> for_ (0 .. floor (w / b)) \xi -> do
          let x = toNumber xi * b
          let y = toNumber yi * b
          fillStyle g "#f8e4bd"
          beginPath g
          roundRect g (x + s * 0.08) (y + s * 0.08) (b - s * 0.16) (b - s * 0.16) (s * 0.18)
          fill g
          for_ (0 .. 2) \k -> do
            let i = (yi * 10 + xi) * 6 + k * 2
            circle g (x + b * (0.25 + rv rs i * 0.5)) (y + b * (0.25 + rv rs (i + 1) * 0.5)) (s * 0.05) "#e1bd84"
    , anim: Nothing
    }
  , { name: "おはなばたけ"
    , paint: \g w h s -> do
        vgrad g w h [ "#9fdcff", "#d6f0ff", "#f2fbff" ]
        cloud g (w * 0.25) (h * 0.12) (s * 0.8) 0.9
        cloud g (w * 0.75) (h * 0.24) (s * 0.6) 0.9
        fillStyle g "#b9e88a"
        beginPath g
        moveTo g 0.0 h
        lineTo g 0.0 (h * 0.58)
        quadTo g (w * 0.35) (h * 0.5) (w * 0.7) (h * 0.6)
        quadTo g (w * 0.9) (h * 0.55) w (h * 0.58)
        lineTo g w h
        fill g
        fillStyle g "#9fdc6c"
        beginPath g
        moveTo g 0.0 h
        lineTo g 0.0 (h * 0.74)
        quadTo g (w * 0.55) (h * 0.64) w (h * 0.76)
        lineTo g w h
        fill g
        let rs = randoms 21 68
        let cs = [ "#ff8fb3", "#ffffff", "#b7a6ff", "#ffb36b" ]
        for_ (0 .. 33) \i -> do
          let y = h * (0.62 + rv rs (i * 2) * 0.36)
          flower g (rv rs (i * 2 + 1) * w) y (s * (0.05 + (y / h - 0.6) * 0.18)) (fromMaybe "#fff" (cs !! (i `mod` 4)))
    , anim: Nothing
    }
  , { name: "うみ"
    , paint: \g w h s -> do
        vgrad g w h [ "#b8f1f6", "#6fd7e6", "#3cb7d6" ]
        fillStyle g "rgba(255,255,255,.22)"
        for_ (0 .. 3) \i -> do
          let x = w * (0.1 + toNumber i * 0.28)
          beginPath g
          moveTo g x 0.0
          lineTo g (x + s * 0.6) 0.0
          lineTo g (x + s * 1.6) (h * 0.75)
          lineTo g (x + s * 0.6) (h * 0.75)
          fill g
        fillStyle g "#ffe9b0"
        beginPath g
        moveTo g 0.0 h
        lineTo g 0.0 (h * 0.93)
        quadTo g (w / 2.0) (h * 0.89) w (h * 0.94)
        lineTo g w h
        fill g
        let rs = randoms 17 10
        for_ (0 .. 4) \i -> do
          let x = rv rs (i * 2) * w
          let y = h * (0.95 + rv rs (i * 2 + 1) * 0.04)
          fillStyle g "#ff9e8a"
          beginPath g
          for_ (0 .. 9) \k -> do
            let a = toNumber k * 0.628 - 1.57
            let rr = if k `mod` 2 == 1 then s * 0.05 else s * 0.12
            lineTo g (x + cos a * rr) (y + sin a * rr)
          fill g
    , anim: Just \g w h s t -> do
        strokeStyle g "rgba(40,170,110,.6)"
        lineWidth g (s * 0.12)
        roundCaps g
        for_ [ { x: 0.1, l: 2.4 }, { x: 0.18, l: 1.6 }, { x: 0.86, l: 2.0 }, { x: 0.94, l: 2.8 } ] \sw -> do
          let bx = w * sw.x
          beginPath g
          moveTo g bx (h * 0.95)
          for_ (1 .. 6) \k -> do
            let kk = toNumber k
            lineTo g (bx + sin (t / 800.0 + kk * 0.8 + sw.x * 9.0) * s * 0.18 * kk / 3.0) (h * 0.95 - kk * s * sw.l / 6.0)
          stroke g
        bubbles g w h s t 29 seaRs 7 "rgba(255,255,255,.8)" (s * 0.025)
    }
  , { name: "しましま"
    , paint: \g w h s -> do
        fillStyle g "#d9f6ee"
        fillRect g 0.0 0.0 w h
        fillStyle g "#bfeee1"
        let n = floor ((w + h) / (s * 1.2)) + 1
        for_ (0 .. n) \i -> do
          let x = -h + toNumber i * s * 1.2
          beginPath g
          moveTo g x h
          lineTo g (x + s * 0.6) h
          lineTo g (x + s * 0.6 + h) 0.0
          lineTo g (x + h) 0.0
          fill g
    , anim: Nothing
    }
  , { name: "ゆきやま"
    , paint: \g w h s -> do
        vgrad g w h [ "#8fcfff", "#c4e6ff", "#eef8ff" ]
        cloud g (w * 0.3) (h * 0.1) (s * 0.7) 0.9
        fillStyle g "#ffffff"
        beginPath g
        moveTo g 0.0 h
        lineTo g 0.0 (h * 0.62)
        lineTo g (w * 0.32) (h * 0.4)
        lineTo g (w * 0.58) (h * 0.64)
        lineTo g (w * 0.8) (h * 0.48)
        lineTo g w (h * 0.6)
        lineTo g w h
        fill g
        fillStyle g "#d4e6f7"
        beginPath g
        moveTo g (w * 0.32) (h * 0.4)
        lineTo g (w * 0.58) (h * 0.64)
        lineTo g (w * 0.4) h
        lineTo g (w * 0.32) h
        fill g
        beginPath g
        moveTo g (w * 0.8) (h * 0.48)
        lineTo g w (h * 0.6)
        lineTo g w (h * 0.75)
        fill g
    , anim: Just \g w h s t -> do
        let rs = snowRs
        for_ (0 .. 23) \i -> do
          let
            sp = 0.015 + rv rs (i * 4) * 0.03
            x0 = rv rs (i * 4 + 1) * w
            ph = rv rs (i * 4 + 2) * h
            y = modN (t * sp * s / 60.0 + ph) h
            x = x0 + sin (t / 900.0 + toNumber i) * s * 0.3
            rad = s * (0.03 + rv rs (i * 4 + 3) * 0.04)
            half = rad * 1.25 + 2.0
          sprite ("snow" <> show i <> "/" <> show s) (half * 2.0) (half * 2.0) half half
            ( \c -> do
                circle c 0.0 0.0 (rad * 1.25) "rgba(120,160,210,.35)"
                circle c 0.0 0.0 rad "#fff"
            )
            g x y
    }
  , { name: "レモン"
    , paint: \g w h s -> do
        fillStyle g "#fff8d6"
        fillRect g 0.0 0.0 w h
        let rs = randoms 13 27
        for_ (0 .. 8) \i -> do
          let
            x = rv rs (i * 3) * w
            y = rv rs (i * 3 + 1) * h
            rad = s * (0.5 + rv rs (i * 3 + 2) * 0.4)
          circle g x y rad "rgba(255,214,70,.45)"
          circle g x y (rad * 0.86) "rgba(255,244,190,.9)"
          strokeStyle g "rgba(255,214,70,.55)"
          lineWidth g (s * 0.03)
          for_ (0 .. 7) \k -> do
            let a = toNumber k * 0.785
            beginPath g
            moveTo g x y
            lineTo g (x + cos a * rad * 0.8) (y + sin a * rad * 0.8)
            stroke g
    , anim: Nothing
    }
  ]

-- | Whether theme i moves (and so must be painted every frame).
animated :: Int -> Boolean
animated i = case themes !! i of
  Just th -> isJust th.anim
  Nothing -> false

-- | Paint theme i; `marks` adds fixed board details to the cached still layer.
draw :: Ctx -> Int -> Number -> Number -> Number -> Number -> (Ctx -> Number -> Effect Unit) -> Effect Unit
draw g i w h s t marks = case themes !! i of
  Nothing -> pure unit
  Just th -> do
    cached ("bg" <> show i) (floor w) (floor h) (\c -> th.paint c w h s *> marks c s) g
    case th.anim of
      Just a -> a g w h s t
      Nothing -> pure unit
