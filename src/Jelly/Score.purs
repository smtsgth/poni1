-- | Points for clearing jellies, and the garbage they send in a battle.
module Jelly.Score (Cleared, clearScore, garbageFor) where

import Prelude

import Data.Array (length, nub, (!!))
import Data.Foldable (sum)
import Data.Maybe (fromMaybe)

-- | One group that cleared: how many jellies, and their colour.
type Cleared = { size :: Int, color :: Int }

chainTable :: Array Int
chainTable = [ 0, 8, 16, 32, 64, 96, 128, 160, 192, 224, 256, 288, 320, 352, 384, 416, 448, 480, 512 ]

-- | Points for the groups cleared at chain number `chain` (1 for the first).
-- | Longer chains, bigger groups and more colours at once multiply the points.
clearScore :: Int -> Array Cleared -> Int
clearScore chain groups = n * 10 * max 1 bonus
  where
  n = sum (map _.size groups)
  bonus = fromMaybe 512 (chainTable !! (chain - 1))
    + sum (map (\gp -> if gp.size > 4 then min 10 (gp.size - 3) else 0) groups)
    + fromMaybe 24 ([ 0, 0, 3, 6, 12, 24 ] !! length (nub (map _.color groups)))

-- | Garbage sent for `points` (including last time's leftover), and the new leftover.
-- | Nothing is sent when playing alone.
garbageFor :: Boolean -> Int -> { send :: Int, carry :: Int }
garbageFor versus points
  | versus = { send: points / 70, carry: points `mod` 70 }
  | otherwise = { send: 0, carry: 0 }
