-- | The twenty pictures for the page's background: ten bright patterns (sky, soda, strawberry
-- | milk, melon, biscuit, flower field, sea, stripes, snow mountain and lemon) and ten
-- | landscapes (rainbow hills, cherry blossoms, sunflowers, a forest, sunset, autumn, Mount
-- | Fuji, a farm, a meadow and orange groves). `Jelly.Backgrounds` puts them on the page.
-- |
-- | Each `paint` gets the context `g`, the picture size `w` x `h` and the cell size `s`, and
-- | fills the whole picture: shapes are placed as fractions of `w` and `h` and sized as
-- | multiples of `s`, so one description fits any window. Scattered things take their places
-- | from `randoms` with a fixed seed (`rv` reads them), so a picture is the same every time.
module Jelly.Paintings (Painting, paintings) where

import Prelude

import Data.Array (length, mapWithIndex, zip, (!!), (..))
import Data.Foldable (for_)
import Data.Int (floor, toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (cos, sin)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Jelly.Core (randoms)
import Jelly.Gfx (Ctx, arc, beginPath, circle, closePath, ellipse, fill, fillRect, fillStyle, lineTo, lineWidth, linearFill, moveTo, quadTo, roundCaps, roundRect, stroke, strokeStyle)

-- | A picture's name, and how to paint it at a width, height and cell size.
type Painting =
  { name :: String
  , paint :: Ctx -> Number -> Number -> Number -> Effect Unit
  }

paintings :: Array Painting
paintings = patterns <> scenes

-- ---- the pieces they are made of ----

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

-- | The two soft clouds of most landscapes.
skyClouds :: Ctx -> Number -> Number -> Number -> Effect Unit
skyClouds g w h s = do
  cloud g (w * 0.25) (h * 0.14) (s * 0.7) 0.85
  cloud g (w * 0.72) (h * 0.24) (s * 0.55) 0.8

-- | A sun at (x, y): a faint wide glow and a pale disc of radius `r`.
sun :: Ctx -> Number -> Number -> Number -> Effect Unit
sun g x y r = do
  circle g x y (r * 1.6) "rgba(255,250,200,.5)"
  circle g x y r "#fff3a8"

-- ---- the patterns ----

patterns :: Array Painting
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

-- ---- the landscapes ----

scenes :: Array Painting
scenes =
  [ { name: "にじのおか"
    , paint: \g w h s -> do
        -- Rainbow hills: sky and clouds, six half-circle bands (red to violet, each a bit smaller than the last)
        -- centred low on the picture, then two green hills in front that hide the rainbow's feet.
        vgrad g w h [ "#7cc8ff", "#bfe6ff", "#effaff" ]
        skyClouds g w h s
        roundCaps g
        lineWidth g (s * 0.16)
        for_ (zip (0 .. 5) [ "#ff8a8a", "#ffb870", "#ffe27a", "#8fdc8f", "#7cc4ff", "#b49cff" ]) \(Tuple k c) -> do
          strokeStyle g c
          beginPath g
          arc g (w * 0.5) (h * 0.62) (w * 0.62 - toNumber k * s * 0.15) 3.14159 6.28318
          stroke g
        hill g w h (h * 0.72) (s * 0.25) 0.5 "#a6e28a"
        hill g w h (h * 0.84) (s * 0.3) 2.2 "#7fd070"
    }
  , { name: "さくら"
    , paint: \g w h s -> do
        -- Cherry blossoms: a pale pink sky, a grass hill, a brown branch with a side twig, and 20 five-petal
        -- pink blossoms scattered around the branch.
        vgrad g w h [ "#ffe9f1", "#fff3f7", "#ffffff" ]
        hill g w h (h * 0.9) (s * 0.15) 1.0 "#d9f0b8"
        strokeStyle g "#b98a68"
        lineWidth g (s * 0.22)
        roundCaps g
        beginPath g
        moveTo g (w * 1.05) (h * 0.2)
        lineTo g (w * 0.7) (h * 0.3)
        lineTo g (w * 0.35) (h * 0.22)
        stroke g
        lineWidth g (s * 0.1)
        beginPath g
        moveTo g (w * 0.7) (h * 0.3)
        lineTo g (w * 0.62) (h * 0.46)
        stroke g
        let rs = randoms 7 60
        for_ (0 .. 19) \i -> do
          let x = w * (0.3 + rv rs (i * 3) * 0.75)
          let y = h * (0.12 + rv rs (i * 3 + 1) * 0.36)
          flower g x y (s * (0.12 + rv rs (i * 3 + 2) * 0.08)) "#ffc2d6"
    }
  , { name: "ひまわり"
    , paint: \g w h s -> do
        -- Sunflowers: sky with a small sun, two hills, and 30 sunflowers (stem, yellow petals, brown middle);
        -- the lower ones are nearer, so they are drawn bigger.
        vgrad g w h [ "#6cc4ff", "#b4e4ff", "#f2fbff" ]
        sun g (w * 0.8) (h * 0.1) (s * 0.4)
        hill g w h (h * 0.55) (s * 0.3) 0.8 "#9ee27c"
        hill g w h (h * 0.68) (s * 0.2) 2.0 "#7dd066"
        let rs = randoms 9 90
        for_ (0 .. 29) \i -> do
          let x = rv rs (i * 3) * w
          let y = h * (0.66 + rv rs (i * 3 + 1) * 0.32)
          let r = s * (0.16 + (y / h - 0.66) * 0.5)
          fillStyle g "#4aa850"
          fillRect g (x - r * 0.1) y (r * 0.2) (r * 2.0)
          circle g x y (r * 1.25) "#ffd22e"
          circle g x y (r * 0.7) "#a8682a"
    }
  , { name: "もりのみち"
    , paint: \g w h s -> do
        -- Forest path: a light green haze, a far row of 10 pale pines, a nearer row of 9 darker, bigger pines,
        -- a grass hill, and a sandy path that narrows towards the middle.
        vgrad g w h [ "#d8f5c8", "#b8ecb0", "#8fdc98" ]
        let rs = randoms 11 60
        for_ (0 .. 9) \i -> pine g (rv rs (i * 2) * w) (h * (0.3 + rv rs (i * 2 + 1) * 0.1)) (s * 1.6) "#8cd69c"
        for_ (0 .. 8) \i -> pine g (rv rs (i * 2 + 20) * w) (h * (0.5 + rv rs (i * 2 + 21) * 0.1)) (s * 2.2) "#5fc27a"
        hill g w h (h * 0.9) (s * 0.2) 0.3 "#c6ec9a"
        fillStyle g "#f4e2b0"
        beginPath g
        moveTo g (w * 0.4) h
        lineTo g (w * 0.47) (h * 0.7)
        lineTo g (w * 0.53) (h * 0.7)
        lineTo g (w * 0.7) h
        closePath g
        fill g
    }
  , { name: "ゆうやけ"
    , paint: \g w h s -> do
        -- Sunset: an orange-to-pink sky, a big sun low in the middle, its light on the ground as seven shortening
        -- bars (a reflection), a pink hill and two faint clouds.
        vgrad g w h [ "#ffd5a8", "#ffb4a2", "#ff9fb8" ]
        sun g (w * 0.5) (h * 0.62) (s * 0.8)
        fillStyle g "#ffc89a"
        fillRect g 0.0 (h * 0.72) w (h * 0.28)
        for_ (0 .. 6) \k -> do
          fillStyle g "rgba(255,243,168,.65)"
          let ww = s * (1.0 - toNumber k * 0.12)
          fillRect g (w * 0.5 - ww / 2.0) (h * 0.73 + toNumber k * s * 0.22) ww (s * 0.07)
        hill g w h (h * 0.78) (s * 0.1) 1.0 "#f59ab0"
        cloud g (w * 0.25) (h * 0.2) (s * 0.6) 0.55
        cloud g (w * 0.78) (h * 0.32) (s * 0.5) 0.5
    }
  , { name: "こうよう"
    , paint: \g w h s -> do
        -- Autumn: a pale sky, two orange hills, eight round trees alternating red-orange and yellow, and clouds.
        vgrad g w h [ "#cfeaff", "#eaf6ff", "#fff8e8" ]
        hill g w h (h * 0.6) (s * 0.3) 0.4 "#ffc27a"
        hill g w h (h * 0.75) (s * 0.25) 1.7 "#ffa05c"
        let rs = randoms 13 40
        for_ (0 .. 7) \i -> round g (rv rs (i * 2) * w) (h * (0.62 + rv rs (i * 2 + 1) * 0.3)) (s * 1.4) (if i `mod` 2 == 0 then "#ff7a4a" else "#ffbf3f")
        skyClouds g w h s
    }
  , { name: "ふじさん"
    , paint: \g w h s -> do
        -- Mount Fuji: sky, a blue mountain as a wide triangle with a white snow cap (a zigzag edge), a lake
        -- below it with five faint reflection lines, and a green bank in front.
        vgrad g w h [ "#8fd0ff", "#c9ebff", "#f4fbff" ]
        fillStyle g "#7aa6d8"
        beginPath g
        moveTo g (w * 0.5) (h * 0.2)
        lineTo g (w * 1.2) (h * 0.7)
        lineTo g (w * (-0.2)) (h * 0.7)
        closePath g
        fill g
        fillStyle g "#fff"
        beginPath g
        moveTo g (w * 0.5) (h * 0.2)
        lineTo g (w * 0.64) (h * 0.32)
        lineTo g (w * 0.56) (h * 0.3)
        lineTo g (w * 0.5) (h * 0.36)
        lineTo g (w * 0.44) (h * 0.3)
        lineTo g (w * 0.36) (h * 0.32)
        closePath g
        fill g
        fillStyle g "#8fd8e8"
        fillRect g 0.0 (h * 0.7) w (h * 0.3)
        fillStyle g "rgba(255,255,255,.55)"
        for_ (0 .. 4) \k -> fillRect g (w * 0.3 + toNumber k * s * 0.1) (h * 0.76 + toNumber k * s * 0.4) (w * 0.4) (s * 0.05)
        hill g w h (h * 0.9) (s * 0.1) 0.5 "#9ee27c"
    }
  , { name: "ぼくじょう"
    , paint: \g w h s -> do
        -- Farm: sky and sun, three hills, a red barn (walls, a roof triangle and a white door), a row of
        -- fence posts with one rail, and clouds.
        vgrad g w h [ "#8fd2ff", "#c8ecff", "#effaff" ]
        sun g (w * 0.18) (h * 0.1) (s * 0.35)
        hill g w h (h * 0.5) (s * 0.3) 0.2 "#a8e68a"
        hill g w h (h * 0.64) (s * 0.25) 1.5 "#86d46e"
        hill g w h (h * 0.82) (s * 0.2) 3.0 "#6cc460"
        fillStyle g "#ff7a6a"
        fillRect g (w * 0.62) (h * 0.5) (s * 1.2) (s * 0.9)
        fillStyle g "#c8453a"
        beginPath g
        moveTo g (w * 0.62 - s * 0.1) (h * 0.5)
        lineTo g (w * 0.62 + s * 0.6) (h * 0.5 - s * 0.6)
        lineTo g (w * 0.62 + s * 1.3) (h * 0.5)
        closePath g
        fill g
        fillStyle g "#fff"
        fillRect g (w * 0.62 + s * 0.4) (h * 0.5 + s * 0.35) (s * 0.4) (s * 0.55)
        fillStyle g "#fffaf0"
        for_ (0 .. 6) \k -> do
          fillRect g (w * 0.05 + toNumber k * w * 0.16) (h * 0.74) (s * 0.07) (s * 0.5)
        fillRect g 0.0 (h * 0.8) w (s * 0.07)
        skyClouds g w h s
    }
  , { name: "くさはら"
    , paint: \g w h s -> do
        -- Meadow: sky, a far hill, a flat green field, 25 small flowers in white, pink and yellow, and clouds.
        vgrad g w h [ "#9fdcff", "#d8f2ff", "#e8fbd8" ]
        hill g w h (h * 0.6) (s * 0.25) 0.9 "#b4ee90"
        fillStyle g "#9be67c"
        fillRect g 0.0 (h * 0.74) w h
        let rs = randoms 17 80
        let petals = [ "#fff", "#ffc2d6", "#ffe27a" ]
        for_ (0 .. 24) \i -> do
          let x = rv rs (i * 3) * w
          let y = h * (0.74 + rv rs (i * 3 + 1) * 0.25)
          let size = s * (0.07 + rv rs (i * 3 + 2) * 0.05)
          flower g x y size (fromMaybe "#fff" (petals !! (i `mod` 3)))
        skyClouds g w h s
    }
  , { name: "みかんばたけ"
    , paint: \g w h s -> do
        -- Orange groves: a pale sky and far hill, then four rows of trees that grow bigger towards the front,
        -- each tree with four small oranges, and clouds.
        vgrad g w h [ "#bfe6ff", "#e4f6ff", "#f2fbe0" ]
        hill g w h (h * 0.4) (s * 0.3) 2.5 "#bfe8a0"
        for_ (0 .. 3) \row -> do
          let y = h * (0.45 + toNumber row * 0.15)
          let sz = s * (0.9 + toNumber row * 0.35)
          let rs = randoms (30 + row) 40
          for_ (0 .. 4) \k -> do
            let x = (toNumber k + 0.3 + rv rs k * 0.4) * w / 5.0
            round g x (y + sz * 0.6) sz "#58c060"
            for_ (0 .. 3) \m -> circle g (x + (rv rs (m * 2 + 10) - 0.5) * sz * 0.8) (y + sz * 0.6 - sz * 0.5 - rv rs (m * 2 + 11) * sz * 0.5) (sz * 0.09) "#ff9a2e"
        skyClouds g w h s
    }
  ]
