-- | Short-lived effects on a board: lights flying off popped jellies and chain words.
module Jelly.Effects
  ( textMs
  , sparkOrb
  , sparkStar
  , sparkRing
  , fullTurn
  , sparks
  , chainText
  , ageParticles
  , ageTexts
  ) where

import Prelude

import Data.Array (filter, (!!), (..))
import Data.Int (toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (cos, sin)
import Jelly.Core (FText, Particle, randoms)

-- | How long a chain word stays up, in ms.
textMs :: Number
textMs = 1100.0

-- | The kinds of light (`Particle.k`).
sparkOrb :: Int
sparkOrb = 0

sparkStar :: Int
sparkStar = 1

sparkRing :: Int
sparkRing = 2

-- | 2π, as the effects were tuned with.
fullTurn :: Number
fullTurn = 6.2832

-- | The sizes and speeds below are pixels on a cell this wide.
designCell :: Number
designCell = 120.0

-- | The speeds are per frame of this many ms.
frameMs :: Number
frameMs = 16.0

-- | The effects stop getting fancier past chain `levelCap`, and there are never more
-- | orbs or stars than these. Curved paths and a ring start at chain `curveFrom`, stars at
-- | `starsFrom`, launches in waves at `wavesFrom`.
levelCap :: Int
levelCap = 6

orbsMax :: Int
orbsMax = 20

starsMax :: Int
starsMax = 4

curveFrom :: Int
curveFrom = 2

starsFrom :: Int
starsFrom = 3

wavesFrom :: Int
wavesFrom = 4

-- | The orbs: how unevenly they are spread round, their speed and size (plus up to the
-- | spread), their life in ms (longer for high chains), the gap between waves and how much
-- | the path curves per chain link.
orbLook ::
  { jitter :: Number, speed :: Number, speedSpread :: Number, size :: Number, sizeSpread :: Number
  , life :: Number, lifeSpread :: Number, lifePerLevel :: Number, waveGap :: Number, swirl :: Number
  }
orbLook =
  { jitter: 0.8, speed: 4.0, speedSpread: 6.0, size: 7.0, sizeSpread: 6.0
  , life: 650.0, lifeSpread: 300.0, lifePerLevel: 70.0, waveGap: 110.0, swirl: 0.012
  }

waves :: Int
waves = 3

-- | The stars: the same, plus the angle they are turned by, the upward push and their spin.
starLook ::
  { jitter :: Number, turned :: Number, speed :: Number, speedSpread :: Number, lift :: Number
  , size :: Number, sizeSpread :: Number, spin :: Number, life :: Number, lifePerLevel :: Number
  }
starLook =
  { jitter: 0.6, turned: 0.4, speed: 2.0, speedSpread: 2.5, lift: 1.2
  , size: 9.0, sizeSpread: 5.0, spin: 0.03, life: 1000.0, lifePerLevel: 80.0
  }

-- | The ring: its first radius in cells, life in ms and growth (cells per ms).
ringLook :: { size :: Number, life :: Number, growth :: Number }
ringLook = { size: 0.25, life: 450.0, growth: 0.0022 }

-- | Lights that fly off the jelly of colour `c` at column x, row y when chain
-- | number `chain` pops it: one orb per chain, and the higher the chain the
-- | fancier they get: curved paths, a ring and stars, launches in waves.
sparks :: Int -> Int -> Int -> Int -> Int -> Array Particle
sparks seed chain col row c = orbs <> stars <> rings
  where
  -- three random numbers per orb, and some spare for the stars
  rs = randoms seed (3 * nOrbs + 16)
  r k = fromMaybe 0.0 (rs !! k)
  x = toNumber col + 0.5
  y = toNumber row - 0.5
  level = min levelCap chain
  nOrbs = min orbsMax chain
  nStars = if chain >= starsFrom then min starsMax (chain - 1) else 0
  swirl = if chain >= curveFrom then orbLook.swirl * toNumber level else 0.0
  base = { x, y, vx: 0.0, vy: 0.0, l: 1.0, r: 0.0, c, k: sparkOrb, w: 0.0, d: 0.0, life: 0.0 }
  orbs = map orb (0 .. (nOrbs - 1))
  orb k =
    let
      a = (toNumber k + r (k * 3) * orbLook.jitter) / toNumber nOrbs * fullTurn
      v = (orbLook.speed + r (k * 3 + 1) * orbLook.speedSpread) / designCell
    in
      base
        { vx = cos a * v, vy = sin a * v, r = (orbLook.size + r (k * 3 + 2) * orbLook.sizeSpread) / designCell
        , k = sparkOrb, w = if k `mod` 2 == 0 then swirl else negate swirl
        , d = if chain >= wavesFrom then toNumber (k `mod` waves) * orbLook.waveGap else 0.0
        , life = orbLook.life + r (k * 3 + 2) * orbLook.lifeSpread + orbLook.lifePerLevel * toNumber level
        }
  stars = map star (0 .. (nStars - 1))
  star k =
    let
      a = (toNumber k + r (3 * nOrbs + k) * starLook.jitter) / toNumber nStars * fullTurn + starLook.turned
      v = (starLook.speed + r (3 * nOrbs + k + 4) * starLook.speedSpread) / designCell
    in
      base
        { vx = cos a * v, vy = sin a * v - starLook.lift / designCell, r = (starLook.size + r (3 * nOrbs + k + 8) * starLook.sizeSpread) / designCell
        , k = sparkStar, w = starLook.spin, d = 0.0, life = starLook.life + starLook.lifePerLevel * toNumber level
        }
  rings =
    if chain >= curveFrom then [ base { vx = 0.0, vy = 0.0, r = ringLook.size, k = sparkRing, w = 0.0, d = 0.0, life = ringLook.life } ]
    else []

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
  k = dt / frameMs
  step p
    | p.d > 0.0 = p { d = p.d - dt }
    | otherwise =
        let
          ang = p.w * k
          vx = p.vx * cos ang - p.vy * sin ang
          vy = p.vx * sin ang + p.vy * cos ang
        in
          p { x = p.x + vx * k, y = p.y + vy * k, vx = vx, vy = vy, l = p.l - dt / p.life
            , r = if p.k == sparkRing then p.r + ringLook.growth * dt else p.r
            }

ageTexts :: Number -> Array FText -> Array FText
ageTexts dt ts = filter (\t -> t.t < textMs) (map (\t -> t { t = t.t + dt }) ts)
