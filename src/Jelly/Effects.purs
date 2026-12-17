-- | Short-lived effects on a board: sparks from popped jellies and chain words.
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

-- | Eight sparks flying out of the jelly of colour `c` at column x, row y.
sparks :: Int -> Int -> Int -> Int -> Array Particle
sparks seed col row c = map spark (0 .. 7)
  where
  rs = randoms seed 24
  r k = fromMaybe 0.0 (rs !! k)
  x = toNumber col + 0.5
  y = toNumber row - 0.5
  spark k =
    let
      a = r (k * 3) * 6.28
      v = 2.0 + r (k * 3 + 1) * 7.0
      rr = (8.0 + r (k * 3 + 2) * 14.0) / 120.0
    in
      { x, y, vx: cos a * v / 120.0, vy: (sin a * v - 4.0) / 120.0, l: 1.0, r: rr, c }

-- | The word shown over column x, row y for chain number `chain`.
chainText :: Int -> Int -> Int -> FText
chainText chain col row =
  { x: toNumber col + 0.5, y: toNumber row - 0.5, t: 0.0
  , s: if chain > 1 then show chain <> "れんさ！" else "ぷるん！"
  }

-- | Move sparks on by dt ms under gravity, dropping the ones that have faded.
ageParticles :: Number -> Array Particle -> Array Particle
ageParticles dt ps = filter (\p -> p.l > 0.0) (map step ps)
  where
  k = dt / 16.0
  step p = p { x = p.x + p.vx * k, y = p.y + p.vy * k, vy = p.vy + 0.5 / 120.0 * k, l = p.l - dt / 700.0 }

ageTexts :: Number -> Array FText -> Array FText
ageTexts dt ts = filter (\t -> t.t < textMs) (map (\t -> t { t = t.t + dt }) ts)
