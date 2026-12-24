-- | The CPU levels (numbered in `Jelly.Config`): weak, usual and strong (the hand-made
-- | ones, `classic`), neural (`Jelly.AI.Neural`) and the teacher (`Jelly.AI.Teacher`).
-- | `plan` dispatches on the level.
-- | A plan is where to put the pair (column and rotation) and how long to wait first.
-- |
-- | CPU opponent: tries every placement (and, when stronger, the next pair too)
-- | and scores the resulting board.
module Jelly.AI (plan, counter, Traits, traits) where

import Prelude

import Data.Array (all, concatMap, filter, foldl, length, null, (!!), (..))
import Data.Foldable (maximum, minimum, sum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Jelly.AI.Features (features)
import Jelly.AI.Neural (Brain)
import Jelly.AI.Neural as Neural
import Jelly.AI.Teacher as Teacher
import Jelly.AI.Sim (IGrid, Move, at, heights, moves, place, toI)
import Jelly.Config (lostWorth, maxTries, neuralLevel, nextTallFrom, nextTallPenalty, noRating, quickPauseMs, quickStepMs, sideLinkWorth, spawnTallFrom, spawnTallPenalty, stackLinkWorth, strongLevel, tallFrom, tallPenalty, teacherLevel, usualLevel, weakLevel)
import Jelly.Core (AiPlan, Grid, Pair, Piece, cols, dxOf, firstRow, garb, nextRand, rows, spawnX, spawnY)

-- | How each CPU strength plays: randomness added to its
-- | judgement, the pause before it starts moving, the time between its key
-- | presses (ms), and whether it drops the pair at once.
type Traits = { noise :: Number, delay :: Number, stepMs :: Number, hardDrop :: Boolean }

-- | The traits of a level: weak: sloppy and slow; usual: careful but slow; strong, neural
-- | and teacher: quick (`quickPauseMs`, a key every `quickStepMs`) and they drop at once.
traits :: Int -> Traits
traits lv
  | lv == weakLevel = { noise: 140.0, delay: 500.0, stepMs: 260.0, hardDrop: false }
  | lv == usualLevel = { noise: 40.0, delay: 280.0, stepMs: 130.0, hardDrop: false }
  | lv == neuralLevel = { noise: 0.0, delay: quickPauseMs, stepMs: quickStepMs, hardDrop: true }
  | otherwise = { noise: 6.0, delay: quickPauseMs, stepMs: quickStepMs, hardDrop: true }

-- | A placement judged: the grid left, its value and the chain it made.
type Sim = { g :: IGrid, v :: Number, chain :: Int }

-- ---- what the hand-made CPUs count, besides the board measures in `Jelly.Config` ----

-- | A chain worth going for scores its length squared times this, plus `clearedWorth`
-- | for each jelly it clears.
chainWorth :: Int
chainWorth = 160

clearedWorth :: Int
clearedWorth = 4

-- | A shorter pop is worth this in danger (or for a weak CPU), and costs otherwise.
popInDangerWorth :: Number
popInDangerWorth = 150.0

shortPopCost :: Number
shortPopCost = -30.0

-- | In danger, each link of a chain is worth this too.
dangerChainWorth :: Int
dangerChainWorth = 300

-- | Costs each row between the tallest and the shortest column.
spreadPenalty :: Int
spreadPenalty = 4

-- | From this height of the spawn column, the CPUs think themselves in danger.
dangerHeight :: Int
dangerHeight = 8

-- | A cleared point counts above any number of jellies left (`counter`).
counterPointWeight :: Int
counterPointWeight = 100

-- | How much the board a placement leaves counts, and how much the best the next pair
-- | could do from it counts for the usual and the strong CPU.
classicBoardShare :: Number
classicBoardShare = 0.5

usualNextShare :: Number
usualNextShare = 0.5

strongNextShare :: Number
strongNextShare = 0.75

-- | Place a pair and score the board it leaves. The value rewards chains of 2 or more
-- | (squared; under 連鎖縛り, only chains long enough to send), pops a shorter one only in
-- | danger (or when weak), rewards same-colour neighbours and punishes tall stacks, a high
-- | middle and uneven columns. A placement that blocks the spawn point is worth `lostWorth`.
simPlace :: Int -> IGrid -> Move -> Int -> Int -> Int -> Boolean -> Maybe Sim
simPlace minChain g0 m a b lv danger = map score (place g0 m a b)
  where
  -- the shortest chain worth going for: 2, or more under 連鎖縛り
  wanted = max 2 minChain
  score r =
    let
      g = r.g
      hs = heights g
      h x = fromMaybe 0 (hs !! x)
      chainV
        | r.chain >= wanted = toNumber (r.chain * r.chain * chainWorth + r.cleared * clearedWorth)
        | r.chain >= 1 = if danger || lv == weakLevel then popInDangerWorth else shortPopCost
        | otherwise = 0.0
      dangerV = if danger then toNumber (r.chain * dangerChainWorth) else 0.0
      link x y =
        let
          c = at g x y
        in
          if c < 0 || c == garb then 0
          else (if x + 1 < cols && at g (x + 1) y == c then sideLinkWorth else 0) + (if y + 1 < rows && at g x (y + 1) == c then stackLinkWorth else 0)
      links = sum (concatMap (\y -> map (\x -> link x y) (0 .. (cols - 1))) (firstRow .. (rows - 1)))
      tall = sum (map (\x -> max 0 (h x - tallFrom) * tallPenalty) (0 .. (cols - 1)))
      centre = max 0 (h spawnX - spawnTallFrom) * spawnTallPenalty + max 0 (h (spawnX + 1) - nextTallFrom) * nextTallPenalty
      spread = (fromMaybe 0 (maximum hs) - fromMaybe 0 (minimum hs)) * spreadPenalty
      v = chainV + dangerV + toNumber (links - tall - centre - spread)
    in
      if at g spawnX spawnY >= 0 then { g, v: lostWorth, chain: r.chain } else { g, v, chain: r.chain }

-- | Pick a placement for the current pair. `minChain` is the shortest chain that sends
-- | garbage (1 = no 連鎖縛り). The teacher needs no telling: it waits for longer chains
-- | than the rule can ask for.
plan :: Int -> Maybe Brain -> Int -> Grid -> Piece -> Pair -> Int -> AiPlan
plan minChain brain lv grid cur nx seed = case brain of
  Just b | lv == neuralLevel -> Neural.plan minChain b grid cur nx seed
  _ | lv == teacherLevel -> Teacher.plan grid cur nx seed
  _ -> classic minChain (min strongLevel lv) grid cur nx seed

-- | The hand-made CPUs: rate each placement by rules of thumb. The usual and strong ones also
-- | look at the best the next pair could do afterwards (the strong one counts it more);
-- | `noise` is added so weaker CPUs err.
classic :: Int -> Int -> Grid -> Piece -> Pair -> Int -> AiPlan
classic minChain lv grid cur nx seed =
  let
    g0 = toI grid
    danger = (fromMaybe 0 (heights g0 !! spawnX)) >= dangerHeight
    tr = traits lv
    step acc m =
      case simPlace minChain g0 m cur.a cur.b lv danger of
        Nothing -> acc
        Just r1 ->
          let
            Tuple s' n = nextRand acc.s
            v2 =
              if lv >= usualLevel && r1.chain == 0 then
                let
                  b2 = foldl (\best m2 -> case simPlace minChain r1.g m2 nx.a nx.b lv danger of
                    Just r2 | r2.v > best -> r2.v
                    _ -> best) noRating moves
                in
                  if b2 > noRating then r1.v * classicBoardShare + b2 * (if lv == strongLevel then strongNextShare else usualNextShare) else r1.v
              else r1.v
            v = v2 + (n - 0.5) * tr.noise
          in
            if v > acc.best then { s: s', best: v, m: Just m } else acc { s = s' }
    res = foldl step { s: seed, best: noRating, m: Nothing } moves
  in
    case res.m of
      Just m -> { x: m.x, r: m.r, t: -tr.delay, tries: 0, feat: [] }
      Nothing -> { x: cur.x, r: cur.r, t: -tr.delay, tries: maxTries, feat: [] }

-- | Garbage is announced. A plan that would clear nothing gives way to the placement
-- | that scores the most now, however short the chain: it cancels some of what is coming,
-- | or at least makes room for it (ties: the fewest jellies left). Only placements the
-- | pair can still get to along its row count, and the plan stays when none of them
-- | clears anything.
counter :: Grid -> Piece -> AiPlan -> AiPlan
counter grid cur p =
  if maybe false clears (place g { x: p.x, r: p.r } cur.a cur.b) then p
  else case foldl better Nothing moves of
    Just o -> p { x = o.m.x, r = o.m.r, tries = 0, feat = if null p.feat then [] else features o.res }
    Nothing -> p
  where
  g = toI grid
  -- something pops, and the spawn point stays free
  clears r = r.chain > 0 && at r.g spawnX spawnY < 0
  reach m =
    let
      xs = [ cur.x, cur.x + dxOf cur.r, m.x, m.x + dxOf m.r ]
    in
      all (\x -> at g x cur.y < 0) (fromMaybe 0 (minimum xs) .. fromMaybe 0 (maximum xs))
  worth r = r.points * counterPointWeight - length (filter (_ >= 0) r.g)
  better best m = case place g m cur.a cur.b of
    Just res | clears res && reach m && maybe true (\b -> worth res > worth b.res) best -> Just { m, res }
    _ -> best
