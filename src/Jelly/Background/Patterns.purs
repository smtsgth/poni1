-- | Ten bright pattern backgrounds: sky, soda, strawberry milk, melon, biscuit,
-- | flower field, sea, stripes, snow mountain and lemon.
module Jelly.Background.Patterns (patterns) where

import Prelude

import Data.Array ((!!), (..))
import Data.Foldable (for_)
import Data.Int (floor, toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (cos, sin)
import Jelly.Gfx (beginPath, circle, fill, fillRect, fillStyle, lineTo, lineWidth, moveTo, quadTo, roundCaps, roundRect, stroke, strokeStyle)
import Jelly.Core (randoms)
import Jelly.Background.Paint (Theme, cloud, flower, rv, vgrad)

-- | The ten patterns. Each `paint` gets the context `g`, the picture size `w` x `h` and the cell
-- | size `s`, and fills the whole picture; random-looking details come from `randoms` with a fixed
-- | seed, so the picture is the same every time it is painted.
patterns :: Array Theme
patterns =
  [ { name: "あおぞら"
    , paint: \g w h s -> do
        -- Blue sky: a gradient from deep to pale blue, with a pale sun (a wide faint disc and a small bright one)
        -- at the top right. `w` and `h` are the picture size and `s` the cell size, which scales every shape.
        vgrad g w h [ "#6cc4ff", "#a8dcff", "#e2f4ff" ]
        circle g (w * 0.82) (h * 0.08) (s * 0.9) "rgba(255,250,200,.55)"
        circle g (w * 0.82) (h * 0.08) (s * 0.55) "#fff6b8"
    }
  , { name: "ソーダ"
    , paint: \g w h s -> do
        -- Soda: a gradient from foam white to fizzy blue-green, with a pale band of light across the top.
        vgrad g w h [ "#e4fbfb", "#aeeef2", "#74d6e4" ]
        fillStyle g "rgba(255,255,255,.5)"
        fillRect g 0.0 0.0 w (s * 0.3)
    }
  , { name: "いちごミルク"
    , paint: \g w h s -> do
        -- Strawberry milk: a pink wash with rows of darker pink dots, every other row shifted half a step.
        fillStyle g "#ffe3ec"
        fillRect g 0.0 0.0 w h
        let ny = floor (h / (s * 0.5)) + 2
        let nx = floor (w / s) + 2
        for_ (0 .. ny) \y -> for_ (0 .. nx) \x ->
          circle g ((toNumber x + (if y `mod` 2 == 1 then 0.5 else 0.0)) * s) (toNumber y * s * 0.5) (s * 0.1) "#ffc6d8"
    }
  , { name: "メロン"
    , paint: \g w h s -> do
        -- Melon: pale greens with the netting of a melon, 18 wandering white lines of 6 short strokes each
        -- (positions come from a fixed seed, so the picture is the same every time).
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
    }
  , { name: "ビスケット"
    , paint: \g w h s -> do
        -- Biscuit: a baked colour with square paler biscuits in a grid, each with three small dark crumbs.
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
    }
  , { name: "おはなばたけ"
    , paint: \g w h s -> do
        -- Flower field: sky and two clouds, two layers of green hills made of curves, and 34 flowers in four
        -- colours scattered over the hills; the nearer (lower) ones are drawn bigger.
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
    }
  , { name: "うみ"
    , paint: \g w h s -> do
        -- Sea: water that is lighter at the top, four slanted bands of sunlight, a strip of sand at the bottom
        -- and five starfish on it.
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
    }
  , { name: "しましま"
    , paint: \g w h s -> do
        -- Stripes: a mint base with slanting darker stripes, 1.2 cells apart, running over the whole picture.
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
    }
  , { name: "ゆきやま"
    , paint: \g w h s -> do
        -- Snow mountains: sky and a cloud, white peaks, and a shaded blue side on the two nearer peaks.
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
    }
  , { name: "レモン"
    , paint: \g w h s -> do
        -- Lemon: a cream base with nine lemon slices (a yellow rim, a pale inside and eight segment lines)
        -- at random places and sizes.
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
    }
  ]
