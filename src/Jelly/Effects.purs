-- | Short-lived effects on a board: lights flying off popped jellies and chain words.
module Jelly.Effects (textMs, sparks, chainText, ageParticles, ageTexts) where

import Prelude

import Data.Array (filter, (!!), (..))
import Data.Int (toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (cos, sin)
import Jelly.Core (FText, Particle, randoms)

-- | How long a chain word stays up, in ms.
textMs :: Number
textMs = 1100.0

-- | Lights that fly off the jelly of colour `c` at column x, row y when chain
-- | number `chain` pops it: one orb per chain, and the higher the chain the
-- | fancier they get: curved paths (2), a ring and stars (3), launches in waves (4).
sparks :: Int -> Int -> Int -> Int -> Int -> Array Particle
sparks seed chain col row c = orbs <> stars <> rings
  where
  rs = randoms seed (3 * nOrbs + 16)
  r k = fromMaybe 0.0 (rs !! k)
  x = toNumber col + 0.5
  y = toNumber row - 0.5
  level = min 6 chain
  nOrbs = min 20 chain
  nStars = if chain >= 3 then min 4 (chain - 1) else 0
  swirl = if chain >= 2 then 0.012 * toNumber level else 0.0
  base = { x, y, vx: 0.0, vy: 0.0, l: 1.0, r: 0.1, c, k: 0, w: 0.0, d: 0.0, life: 800.0 }
  orbs = map orb (0 .. (nOrbs - 1))
  orb k =
    let
      a = (toNumber k + r (k * 3) * 0.8) / toNumber nOrbs * 6.2832
      v = (4.0 + r (k * 3 + 1) * 6.0) / 120.0
    in
      base
        { vx = cos a * v, vy = sin a * v, r = (7.0 + r (k * 3 + 2) * 6.0) / 120.0
        , k = 0, w = if k `mod` 2 == 0 then swirl else negate swirl
        , d = if chain >= 4 then toNumber (k `mod` 3) * 110.0 else 0.0
        , life = 650.0 + r (k * 3 + 2) * 300.0 + 70.0 * toNumber level
        }
  stars = map star (0 .. (nStars - 1))
  star k =
    let
      a = (toNumber k + r (3 * nOrbs + k) * 0.6) / toNumber nStars * 6.2832 + 0.4
      v = (2.0 + r (3 * nOrbs + k + 4) * 2.5) / 120.0
    in
      base
        { vx = cos a * v, vy = sin a * v - 1.2 / 120.0, r = (9.0 + r (3 * nOrbs + k + 8) * 5.0) / 120.0
        , k = 1, w = 0.03, d = 0.0, life = 1000.0 + 80.0 * toNumber level
        }
  rings = if chain >= 2 then [ base { vx = 0.0, vy = 0.0, r = 0.25, k = 2, w = 0.0, d = 0.0, life = 450.0 } ] else []

-- | The word shown over column x, row y for chain number `chain` (2 or more).
chainText :: Int -> Int -> Int -> FText
chainText chain col row =
  { x: toNumber col + 0.5, y: toNumber row - 0.5, t: 0.0
  , s: show chain <> "れんさ！"
  }

-- | Move the lights on by dt ms: they wait out their delay, then fly along
-- | paths that curve by `w` each frame, and fade over their life.
ageParticles :: Number -> Array Particle -> Array Particle
ageParticles dt ps = filter (\p -> p.l > 0.0) (map step ps)
  where
  k = dt / 16.0
  step p
    | p.d > 0.0 = p { d = p.d - dt }
    | otherwise =
        let
          ang = p.w * k
          vx = p.vx * cos ang - p.vy * sin ang
          vy = p.vx * sin ang + p.vy * cos ang
        in
          p { x = p.x + vx * k, y = p.y + vy * k, vx = vx, vy = vy, l = p.l - dt / p.life
            , r = if p.k == 2 then p.r + 0.0022 * dt else p.r
            }

ageTexts :: Number -> Array FText -> Array FText
ageTexts dt ts = filter (\t -> t.t < textMs) (map (\t -> t { t = t.t + dt }) ts)
