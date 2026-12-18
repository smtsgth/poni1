-- | Ten landscape backgrounds: rainbow hills, cherry blossoms, sunflowers,
-- | a forest, sunset, autumn, Mount Fuji, a farm, a meadow and orange groves.
module Jelly.Background.Scenes (scenes) where

import Prelude

import Data.Array (zip, (..))
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (sin)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Jelly.Background.Paint (Theme, cloud, cloudRs, cloudSprite, flower, hill, modN, pine, round, rv, sprite, vgrad)
import Jelly.Core (randoms)
import Jelly.Gfx (Ctx, arc, beginPath, circle, closePath, ellipse, fill, fillRect, fillStyle, lineTo, lineWidth, moveTo, roundCaps, stroke, strokeStyle)

-- | Soft clouds painted into the still layer.
skyClouds :: Ctx -> Number -> Number -> Number -> Effect Unit
skyClouds g w h s = do
  cloud g (w * 0.25) (h * 0.14) (s * 0.7) 0.85
  cloud g (w * 0.72) (h * 0.24) (s * 0.55) 0.8

sun :: Ctx -> Number -> Number -> Number -> Effect Unit
sun g x y r = do
  circle g x y (r * 1.6) "rgba(255,250,200,.5)"
  circle g x y r "#fff3a8"

-- | Things that drift down: a sprite per piece, swaying a little.
fall :: Ctx -> Number -> Number -> Number -> Number -> String -> Array Number -> Int -> (Ctx -> Number -> Effect Unit) -> Effect Unit
fall g w h s t key rs n draw = for_ (0 .. (n - 1)) \i -> do
  let
    sp = 0.01 + rv rs (i * 4) * 0.02
    x0 = rv rs (i * 4 + 1) * w
    ph = rv rs (i * 4 + 2) * h
    sz = s * (0.07 + rv rs (i * 4 + 3) * 0.05)
    y = modN (t * sp * s / 60.0 + ph) (h + s) - s * 0.5
    x = x0 + sin (t / 800.0 + toNumber i) * s * 0.35
    half = sz * 1.6 + 2.0
  sprite (key <> show i <> "/" <> show s) (half * 2.0) (half * 2.0) half half (\c -> draw c sz) g x y

petals :: Array Number
petals = randoms 41 80

leaves :: Array Number
leaves = randoms 43 80

flies :: Array Number
flies = randoms 47 40

scenes :: Array Theme
scenes =
  [ { name: "にじのおか"
    , paint: \g w h s -> do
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
    , anim: Nothing
    }
  , { name: "さくら"
    , paint: \g w h s -> do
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
    , anim: Just \g w h s t -> fall g w h s t "petal" petals 14 (\c sz -> ellipse c 0.0 0.0 sz (sz * 0.6) 0.6 *> fillStyle c "#ffb6cf" *> fill c)
    }
  , { name: "ひまわり"
    , paint: \g w h s -> do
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
    , anim: Nothing
    }
  , { name: "もりのみち"
    , paint: \g w h s -> do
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
    , anim: Nothing
    }
  , { name: "ゆうやけ"
    , paint: \g w h s -> do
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
    , anim: Nothing
    }
  , { name: "こうよう"
    , paint: \g w h s -> do
        vgrad g w h [ "#cfeaff", "#eaf6ff", "#fff8e8" ]
        hill g w h (h * 0.6) (s * 0.3) 0.4 "#ffc27a"
        hill g w h (h * 0.75) (s * 0.25) 1.7 "#ffa05c"
        let rs = randoms 13 40
        for_ (0 .. 7) \i -> round g (rv rs (i * 2) * w) (h * (0.62 + rv rs (i * 2 + 1) * 0.3)) (s * 1.4) (if i `mod` 2 == 0 then "#ff7a4a" else "#ffbf3f")
        skyClouds g w h s
    , anim: Just \g w h s t -> fall g w h s t "leaf" leaves 14 (\c sz -> ellipse c 0.0 0.0 sz (sz * 0.55) 0.9 *> fillStyle c "#ff8a3c" *> fill c)
    }
  , { name: "ふじさん"
    , paint: \g w h s -> do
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
    , anim: Just \g w h s t -> do
        let rs = cloudRs
        for_ (0 .. 1) \i -> do
          let
            x = modN (t * 0.005 * s / 60.0 * (1.0 + toNumber i) + rv rs (i * 4 + 3) * w * 2.0) (w + s * 4.0) - s * 2.0
          cloudSprite g ("fcloud" <> show i <> "/" <> show s) x (h * (0.14 + toNumber i * 0.16)) (s * 0.6)
    }
  , { name: "ぼくじょう"
    , paint: \g w h s -> do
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
    , anim: Nothing
    }
  , { name: "くさはら"
    , paint: \g w h s -> do
        vgrad g w h [ "#9fdcff", "#d8f2ff", "#e8fbd8" ]
        hill g w h (h * 0.6) (s * 0.25) 0.9 "#b4ee90"
        fillStyle g "#9be67c"
        fillRect g 0.0 (h * 0.74) w h
        let rs = randoms 17 80
        for_ (0 .. 24) \i -> flower g (rv rs (i * 3) * w) (h * (0.74 + rv rs (i * 3 + 1) * 0.25)) (s * (0.07 + rv rs (i * 3 + 2) * 0.05)) (if i `mod` 3 == 0 then "#fff" else if i `mod` 3 == 1 then "#ffc2d6" else "#ffe27a")
        skyClouds g w h s
    , anim: Just \g w h s t -> for_ (0 .. 2) \i -> do
        let
          rs = flies
          x = modN (t * (0.008 + rv rs (i * 4) * 0.006) * s / 60.0 + rv rs (i * 4 + 1) * w) (w + s) - s * 0.5
          y = h * (0.45 + rv rs (i * 4 + 2) * 0.4) + sin (t / 500.0 + toNumber i * 2.0) * s * 0.4
          flap = 0.4 + 0.6 * abs' (sin (t / 120.0 + toNumber i))
          wing = s * 0.14
        fillStyle g (if i == 1 then "#ffd84a" else "#ff9ec0")
        beginPath g
        ellipse g (x - wing * 0.6) y (wing * flap) wing (-0.5)
        ellipse g (x + wing * 0.6) y (wing * flap) wing 0.5
        fill g
        fillStyle g "#5a4a5a"
        fillRect g (x - s * 0.01) (y - wing * 0.7) (s * 0.02) (wing * 1.4)
    }
  , { name: "みかんばたけ"
    , paint: \g w h s -> do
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
    , anim: Nothing
    }
  ]
  where
  abs' x = if x < 0.0 then -x else x
