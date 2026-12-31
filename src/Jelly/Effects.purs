-- | Short-lived effects on a board: lights flying off popped jellies and chain words.
-- | How many there are, how fast they fly and how long they last is set in `Jelly.Look`.
module Jelly.Effects
  ( sparkOrb
  , sparkStar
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
import Jelly.Look (curveFrom, designCell, doubleRingFrom, orbsPerLink, starsPerLink, frameMs, levelCap, orbLook, orbsMax, ringLook, starLook, starsFrom, starsMax, textMs, waves, wavesFrom)
import Jelly.Text as T

-- | The kinds of light (`Particle.k`).
sparkOrb :: Int
sparkOrb = 0

-- | A four-pointed star that turns, from `starsFrom` links on.
sparkStar :: Int
sparkStar = 1

-- | A ring that widens, from `curveFrom` links on.
sparkRing :: Int
sparkRing = 2

-- | 2π, as the effects were tuned with.
fullTurn :: Number
fullTurn = 6.2832

-- | Lights that fly off the jelly of colour `c` at column x, row y when chain
-- | number `chain` pops it: `orbsPerLink` orbs for each link, and the higher the chain the
-- | fancier they get: curved paths, rings and stars, launches in waves.
sparks :: Int -> Int -> Int -> Int -> Int -> Array Particle
sparks seed chain col row c = orbs <> stars <> rings
  where
  -- three random numbers per orb, and some spare for the stars
  rs = randoms seed (3 * nOrbs + 16)
  r k = fromMaybe 0.0 (rs !! k)
  -- the middle of the jelly, in cells from the board's upper left (row 0 is hidden above it)
  x = toNumber col + 0.5
  y = toNumber row - 0.5
  -- how much there is of everything, by the number of the link
  level = min levelCap chain
  nOrbs = min orbsMax (orbsPerLink * chain)
  nStars = if chain >= starsFrom then min starsMax (starsPerLink * (chain - 1)) else 0
  swirl = if chain >= curveFrom then orbLook.swirl * toNumber level else 0.0
  -- an orb at rest where the jelly was
  base = { x, y, vx: 0.0, vy: 0.0, l: 1.0, r: 0.0, c, k: sparkOrb, w: 0.0, d: 0.0, life: 0.0 }
  -- the orbs fly off all around, evenly spread, each a little off its direction and speed
  orbs = map orb (0 .. (nOrbs - 1))
  orb k =
    let
      -- direction and speed; `designCell` turns pixels, as the look was drawn, into cells
      a = (toNumber k + r (k * 3) * orbLook.jitter) / toNumber nOrbs * fullTurn
      v = (orbLook.speed + r (k * 3 + 1) * orbLook.speedSpread) / designCell
    in
      base
        -- every other one curves the other way, and from `wavesFrom` links on they start in waves
        { vx = cos a * v, vy = sin a * v, r = (orbLook.size + r (k * 3 + 2) * orbLook.sizeSpread) / designCell
        , w = if k `mod` 2 == 0 then swirl else negate swirl
        , d = if chain >= wavesFrom then toNumber (k `mod` waves) * orbLook.waveGap else 0.0
        , life = orbLook.life + r (k * 3 + 2) * orbLook.lifeSpread + orbLook.lifePerLevel * toNumber level
        }
  -- the stars likewise, from a turned start so that they fly between the orbs, and a bit upwards
  -- (`0 .. -1` would be two numbers, not none)
  stars = if nStars == 0 then [] else map star (0 .. (nStars - 1))
  star k =
    let
      a = (toNumber k + r (3 * nOrbs + k) * starLook.jitter) / toNumber nStars * fullTurn + starLook.turned
      v = (starLook.speed + r (3 * nOrbs + k + 4) * starLook.speedSpread) / designCell
    in
      base
        { vx = cos a * v, vy = sin a * v - starLook.lift / designCell, r = (starLook.size + r (3 * nOrbs + k + 8) * starLook.sizeSpread) / designCell
        , k = sparkStar, w = starLook.spin, life = starLook.life + starLook.lifePerLevel * toNumber level
        }
  -- rings that widen in place: one, and on long chains a second that starts wider and stays
  rings = ring curveFrom 1.0 <> ring doubleRingFrom 2.0
  ring from size =
    if chain >= from then [ base { r = ringLook.size * size, k = sparkRing, life = ringLook.life * size } ]
    else []

-- | The word shown over column x, row y for chain number `chain` (2 or more).
chainText :: Int -> Int -> Int -> FText
chainText chain col row =
  { x: toNumber col + 0.5, y: toNumber row - 0.5, t: 0.0
  , s: T.chain chain
  }

-- | Move the lights on by dt ms: they wait out their delay, then fly along
-- | paths that curve by `w` each frame, and fade over their life.
ageParticles :: Number -> Array Particle -> Array Particle
ageParticles dt ps = filter (\p -> p.l > 0.0) (map step ps)
  where
  k = dt / frameMs
  step p
    -- (one that has not started yet only waits)
    | p.d > 0.0 = p { d = p.d - dt }
    | otherwise =
        let
          -- its direction turns a little each frame, which bends the path
          ang = p.w * k
          vx = p.vx * cos ang - p.vy * sin ang
          vy = p.vx * sin ang + p.vy * cos ang
        in
          p { x = p.x + vx * k, y = p.y + vy * k, vx = vx, vy = vy, l = p.l - dt / p.life
            , r = if p.k == sparkRing then p.r + ringLook.growth * dt else p.r
            }

-- | Move the chain words on by dt ms; those whose time is over go.
ageTexts :: Number -> Array FText -> Array FText
ageTexts dt ts = filter (\t -> t.t < textMs) (map (\t -> t { t = t.t + dt }) ts)
