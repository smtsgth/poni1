-- | The CPUs. A plan is where to put the pair (column and rotation) and how long to wait
-- | first; `plan` makes one for a CPU of the given level (numbered in `Jelly.Config`), and
-- | `counter` changes it when garbage is announced. There are three kinds of CPU, all built
-- | on trying every placement (`Jelly.Sim`):
-- |
-- |   * the hand-made ones (weak, usual, strong) score each board by rules of thumb;
-- |   * the teacher is hand-made too, and aims for long chains. It is not offered in the
-- |     menus: the neural CPU learns from it and, set to think harder, asks it for advice;
-- |   * the neural one rates each board with a network that learns from play.
module Jelly.AI
  ( plan, counter, traits, goTo
  -- the teacher
  , teacherWorth
  -- the neural CPU
  , Brain, Memory, brainOf, looksAhead, newNet, neuralPlan, deepPlan, learn, rewardOf
  -- the tactics
  , tactical, tacticPlan, classicPlan
  ) where

import Prelude

import Data.Array ((!!), all, any, cons, filter, foldl, head, length, mapMaybe, null, snoc, sortBy, take, uncons, (..))
import Data.Foldable (maximum, minimum, sum)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Jelly.Config (Traits, deepChain, deepDepth, deepFade, deepRating, deepWaste, deepWidth, boardShare, buildWorth, chainWorth, classicBoardShare, clearedWorth, counterPointWeight, dangerChainWorth, dangerSpare, deathReward, deepAim, discount, hiddenUnits, keepLowPenalty, learningExplore, longChain, lookBeam, lookRoots, lostWorth, maxTries, neuralLevel, nextShare, nextTallFrom, nextTallPenalty, noRating, ordinaryClearPoints, popInDangerWorth, quickPauseMs, rewardMax, seedWeight, shortChainCost, shortPopCost, sideLinkWorth, spawnTallFrom, spawnTallPenalty, spreadPenalty, stackLinkWorth, strongLevel, strongTraits, styleSteps, tacticDeepMax, tacticLevel, tacticMix, tacticNoiseScale, tacticOrdinaryLooks, tallDanger, tallFrom, tallPenalty, teacherBeam, teacherLevel, teacherMix, teacherNextShare, thinkBest, thinkLight, usualLooks, waysWeight)
import Jelly.Core (AiPlan, Experience, Grid, IGrid, Pair, Piece, bestBy, bestFirst, cols, dxOf, heightAt, nextRand, spawnX, tallest, toI)
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Preset as Preset
import Jelly.Sim (Move, Result, at, blocked, features, heights, links, longestSeed, moves, nFeatures, place, prior, seedChainAt, seedWaysAt, spawnFullAt, tallestAt)
import Jelly.Tactics as Tactics

-- | Pick a placement for the pair `cur` (`nx` follows it) of a CPU of level `lv`. It goes by
-- | the shortest chain that sends garbage (1 = no 連鎖縛り), the neural CPU's brain and how
-- | the hand-made CPUs play. The teacher needs no telling of 連鎖縛り: it waits for longer
-- | chains than the rule can ask for.
-- | `coming` are the pairs after `nx`, for a CPU that reads further.
plan :: forall r. { minChain :: Int, brain :: Maybe Brain, styles :: Array Traits | r } -> Int -> Grid -> Piece -> Pair -> Array Pair -> Int -> AiPlan
plan env lv grid cur nx coming seed = case env.brain of
  Just b | lv == neuralLevel -> neuralPlan env.minChain b g cur nx seed
  _ | lv == teacherLevel -> teacherPlan g cur nx
  _ -> classicPlan env.minChain (traits env.styles (min strongLevel lv)) g cur nx coming seed
  where
  g = toI grid

-- | A plan to put the pair at a place after a pause (ms), with the features of the board it
-- | leaves if it is to be learned from.
goTo :: Number -> Move -> Array Number -> AiPlan
goTo pause m feat = { x: m.x, r: m.r, t: -pause, tries: 0, feat, presses: 0, seen: 0 }

-- | The plan when the pair fits nowhere: `maxTries` makes the caller drop it where it is.
giveUp :: Number -> Piece -> AiPlan
giveUp pause cur = (goTo pause { x: cur.x, r: cur.r } []) { tries = maxTries }

-- | How a CPU of a level plays: a hand-made one as `styles` says (in the order of the
-- | levels), any other one as quick as the strong one is at first.
traits :: Array Traits -> Int -> Traits
traits styles lv = fromMaybe strongTraits (styles !! lv)

-- | Whether a CPU of level `lv` decides with the tactics (`Jelly.Tactics`): the tactics
-- | CPU, and an ordinary one with 戦術の目.
tactical :: Array Traits -> Int -> Boolean
tactical styles lv = lv == tacticLevel || (lv <= strongLevel && (traits styles lv).tactics > 0)

-- | The tactics' choice for pair `pr` (`nx` follows), from where the pair is (`hand`).
-- | The tactics CPU rates places with the network and looks ahead as far as the neural
-- | CPU's thinking says; an ordinary one rates them with the plain weights, with its own
-- | noise, and looks at the next pair if it does at all. Nothing when every place loses.
tacticPlan
  :: forall r
   . { brain :: Maybe Brain, styles :: Array Traits, style :: Int | r }
  -> Int
  -> Tactics.Sight
  -> Tactics.Hand
  -> Pair
  -> Pair
  -> Int
  -> Maybe { x :: Int, r :: Int }
-- `sight` is what it sees, `hand` where the pair is, `pr` its colours, `nx` the next pair
tacticPlan env lv sight hand pr nx seed = Tactics.plan how sight hand pr nx seed
  where
  tr = traits env.styles lv
  how
    -- the tactics CPU: the network, for wins or for chains as the settings say
    | lv == tacticLevel =
        { rate: blended (toNumber env.style / toNumber styleSteps)
        , deep: deepOf (maybe thinkLight _.think env.brain)
        , mix: tacticMix
        , noise: 0.0
        }
    -- an ordinary CPU that is set to use tactics: plain weights, and its own share of mistakes
    | otherwise =
        { rate: Tactics.linearRate Preset.tacticWeights
        , deep: if tr.depth > 0 then tacticOrdinaryLooks else 0
        , mix: tacticMix
        , noise: tr.noise / tacticNoiseScale
        }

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
  clears r = r.chain > 0 && not (blocked r.g)
  reach m =
    let
      xs = [ cur.x, cur.x + dxOf cur.r, m.x, m.x + dxOf m.r ]
    in
      all (\x -> at g x cur.y < 0) (fromMaybe 0 (minimum xs) .. fromMaybe 0 (maximum xs))
  value r = r.points * counterPointWeight - length (filter (_ >= 0) r.g)
  better best m = case place g m cur.a cur.b of
    Just res | clears res && reach m && maybe true (\b -> value res > value b.res) best -> Just { m, res }
    _ -> best

-- | Every place the pair in hand can go, with what that leads to and the features of the board
-- | it leaves.
placed :: IGrid -> Piece -> Array { m :: Move, r :: Result, f :: Array Number }
placed g cur = mapMaybe (\m -> place g m cur.a cur.b <#> \r -> { m, r, f: features r }) moves

-- ---- the hand-made CPUs (besides `Traits` and the board measures in `Jelly.Config`) ----

-- | A placement judged: the grid left, its value and the chain it made, and the parts of
-- | the value: what was cleared, the neighbours and the height.
type Judged = { g :: IGrid, v :: Number, chain :: Int, pops :: Number, links :: Number, low :: Number }

-- | Place a pair and score the board it leaves. The value rewards chains of 2 or more
-- | (squared; only those long enough to be aimed at, or to send under 連鎖縛り), pops a
-- | shorter one only in danger (or when it goes for anything), rewards same-colour neighbours
-- | and punishes tall stacks, a high middle and uneven columns. A placement that blocks the
-- | spawn point is worth `lostWorth`.
judge :: Traits -> Int -> Boolean -> IGrid -> Move -> Int -> Int -> Maybe Judged
judge tr minChain danger g0 m a b = map score (place g0 m a b)
  where
  -- the pairs read past the first: with them, longer chains are gone for
  reach = max 0 (tr.depth - 1)
  -- the shortest chain worth going for: 2, or more under 連鎖縛り or reading far
  wanted = max 2 (max tr.aim minChain) + reach * deepAim
  score r =
    let
      g = r.g
      -- the board it leaves: how high its columns stand
      hs = heights g
      h = heightAt hs
      chainV
        -- a chain worth going for; the longer, the more by its square
        | r.chain >= wanted = toNumber (r.chain * r.chain * chainWorth + r.cleared * clearedWorth)
        -- a shorter one: welcome in danger or to a CPU that aims for anything, else a waste
        | r.chain >= 1 = if danger || (tr.aim <= 1 && reach == 0) then popInDangerWorth else shortPopCost
        | otherwise = 0.0
      -- in danger every link counts on top, as it brings the pile down
      dangerV = if danger then toNumber (r.chain * dangerChainWorth) else 0.0
      -- what may become groups, and what makes the pile dangerous
      touching = links g
      tall = sum (map (\x -> max 0 (h x - tallFrom) * tallPenalty) (0 .. (cols - 1)))
      centre = max 0 (h spawnX - spawnTallFrom) * spawnTallPenalty + max 0 (h (spawnX + 1) - nextTallFrom) * nextTallPenalty
      spread = (tallest hs - fromMaybe 0 (minimum hs)) * spreadPenalty
      -- what has been built up and not yet set off (in danger there is no time for
      -- it, and it counts less to a CPU told to keep low)
      built
        | reach == 0 || danger = 0.0
        | otherwise = let n = longestSeed g in toNumber (n * n * reach) * buildWorth / max 1.0 tr.low
      pops = chainV + dangerV + built
      linked = toNumber (touching.beside * sideLinkWorth + touching.above * stackLinkWorth) * tr.links
      -- a CPU told to keep lower than usual minds every jelly that is left
      left = toNumber (sum hs * keepLowPenalty)
      height = toNumber (tall + centre + spread) * tr.low + left * max 0.0 (tr.low - 1.0)
      v = pops + linked - height
    in
      { g, v: if blocked g then lostWorth else v, chain: r.chain, pops, links: linked, low: height }

-- | The hand-made CPUs: rate each placement by rules of thumb and, unless something pops,
-- | the best that the pairs ahead (`coming`, the next one first) could do afterwards, as
-- | far as `Traits.depth`; `noise` is added so that weaker CPUs err.
classicPlan :: Int -> Traits -> IGrid -> Piece -> Pair -> Array Pair -> Int -> AiPlan
classicPlan minChain tr g0 cur nx coming seed =
  let
    stands = heights g0
    danger = tr.danger > 0
      && (heightAt stands spawnX >= tr.danger || tallest stands >= tr.danger + dangerSpare)
    -- with all three weights at 0 the pairs ahead would change nothing, so they are not read
    heeds = tr.nextChain > 0.0 || tr.nextLinks > 0.0 || tr.nextLow > 0.0
    ahead = if heeds then take tr.depth ([ nx ] <> coming) else []
    -- what a board reached by a pair ahead is worth
    weigh o =
      if o.v <= lostWorth then lostWorth
      else o.pops * tr.nextChain + o.links * tr.nextLinks - o.low * tr.nextLow
    -- the best the pairs `ps` could do from `g`; `noRating` if none of them can be placed
    best g ps = case uncons ps of
      Nothing -> noRating
      Just { head: p, tail }
        | null tail -> foldl (\b m -> maybe b (max b <<< weigh) (judge tr minChain danger g m p.a p.b)) noRating moves
        | otherwise ->
            let
              -- of all the places for this pair only the `lookBeam` best are read on: each pair more
              -- would otherwise take 22 times as long
              judged = mapMaybe (\m -> judge tr minChain danger g m p.a p.b) moves
              promising = take lookBeam (bestFirst weigh judged)
            in
              foldl (\b o -> max b (onward o tail)) noRating promising
    -- one place and what may follow it: half the board now, half the best later. Nothing
    -- follows a chain, as the board will look quite different, nor a lost game
    onward o ps =
      let
        later = if o.chain == 0 && o.v > lostWorth then best o.g ps else noRating
      in
        if later > noRating then weigh o * classicBoardShare + later * (1.0 - classicBoardShare) else weigh o
    -- the rating of a place with the pairs `ps` read after it, `n` being its noise
    rated ps n o =
      let
        after = if o.chain == 0 then best o.g ps else noRating
      in
        (if after > noRating then o.v * classicBoardShare + after else o.v) + (n - 0.5) * tr.noise
    -- one place for the pair in hand. Its noise is drawn here, in the order of `moves`, so that
    -- the same seed always gives the same choice
    step acc m =
      case judge tr minChain danger g0 m cur.a cur.b of
        Nothing -> acc
        Just o ->
          let
            Tuple s' n = nextRand acc.s
          in
            { s: s', places: snoc acc.places { m, o, n, v: rated (take 1 ahead) n o } }
    places = (foldl step { s: seed, places: [] } moves).places
    -- with more than one pair to read, the best places so far are read further
    finalists =
      if length ahead <= 1 then places
      else map (\p -> p { v = rated ahead p.n p.o }) (take lookRoots (bestFirst _.v places))
  in
    case bestBy _.v finalists of
      Just p -> goTo tr.delay p.m []
      Nothing -> giveUp tr.delay cur

-- ---- the teacher: a hand-made CPU that aims for long chains ----

-- | What the teacher thinks of the board that placement `r` leaves, given its `features`:
-- | small pops made too early are held against it.
teacherRate :: Array Number -> Result -> Number
teacherRate f r
  | blocked r.g = lostWorth
  | otherwise =
      let
        -- feature by number (see the layout in `Jelly.Sim`)
        f' i = fromMaybe 0.0 (f !! i)
        -- danger: the spawn column is nearly full or some column is very tall
        danger = f' spawnFullAt > 0.5 || f' tallestAt > tallDanger
        points = toNumber r.points / ordinaryClearPoints
        popped
          | r.chain == 0 = 0.0
          | danger = points
          | r.chain >= longChain = points
          | otherwise = -shortChainCost * toNumber (longChain - r.chain)
      in
        prior f + seedWeight * f' seedChainAt + waysWeight * f' seedWaysAt + popped

-- | What a placement is worth to the teacher once the next pair `nx` is taken into account:
-- | the rating of the board plus, discounted, the best that `nx` could do from there.
teacherWorth :: Array Number -> Result -> Pair -> Number
teacherWorth f r nx
  | blocked r.g = teacherRate f r
  | otherwise = teacherRate f r + teacherNextShare * teacherBest r.g nx

-- | The best rating over every placement of a pair on a grid.
teacherBest :: IGrid -> Pair -> Number
teacherBest g p = foldl (\b m -> case place g m p.a p.b of
  Nothing -> b
  Just r -> max b (teacherRate (features r) r)) lostWorth moves

-- | The teacher's choice: the placement worth the most (`teacherWorth`) among those whose
-- | board it rates best.
teacherPlan :: IGrid -> Piece -> Pair -> AiPlan
teacherPlan g0 cur nx =
  let
    options = placed g0 cur # map \o -> { m: o.m, r: o.r, f: o.f, v0: teacherRate o.f o.r }
    -- the rating that the `teacherBeam`-th best placement has: worse ones are left out
    cut = fromMaybe lostWorth (map _.v0 (bestFirst _.v0 options !! (teacherBeam - 1)))
    finalists = filter (\o -> o.v0 >= cut) options # map \o -> { m: o.m, v: teacherWorth o.f o.r nx }
  in
    case bestBy _.v finalists of
      Just b -> goTo quickPauseMs b.m []
      Nothing -> giveUp quickPauseMs cur

-- ---- searching the pairs to come ----

-- | A board the search has reached: the first move on the way to it, the points gathered
-- | (in ordinary clears) and its rating.
type Reached = { g :: IGrid, first :: Maybe Move, got :: Number, v :: Number }

-- | Choose a placement knowing the pairs to come (`later`, the next one first): place pair
-- | after pair, keep the best `deepWidth` boards each time, and take the first move of the
-- | best line. Only long chains count for their points; short ones cost.
deepPlan :: Int -> IGrid -> Piece -> Array Pair -> AiPlan
deepPlan minChain g0 cur later =
  case go 1.0 [ { g: g0, first: Nothing, got: 0.0, v: 0.0 } ] (take deepDepth (cons { a: cur.a, b: cur.b } later)) of
    Just m -> goTo quickPauseMs m (maybe [] features (place g0 m cur.a cur.b))
    Nothing -> giveUp quickPauseMs cur
  where
  counted = max minChain deepChain
  go fade states pairs = case uncons pairs of
    Nothing -> head states >>= _.first
    Just { head: p, tail } ->
      let
        next = states >>= \s -> mapMaybe (step fade p s) moves
      in
        -- (when nothing survives the pair, the best line so far stands)
        if null next then head states >>= _.first
        else go (fade * deepFade) (widest (sortBy (\a b -> compare b.v a.v) next)) tail
  step fade p s m = case place s.g m p.a p.b of
    Just r | not (blocked r.g) ->
      let
        scored
          | r.chain == 0 = 0.0
          | r.chain >= counted = toNumber r.points / ordinaryClearPoints
          | otherwise = negate (toNumber r.cleared / deepWaste)
        got = s.got + fade * scored
      in
        Just { g: r.g, first: Just (fromMaybe m s.first), got, v: got + deepRating * teacherRate (features r) r }
    _ -> Nothing
  -- the best boards, each only once
  widest sorted = keep [] sorted
  keep kept rest
    | length kept >= deepWidth = kept
    | otherwise = case uncons rest of
        Nothing -> kept
        Just { head: s, tail } -> keep (if any (\o -> o.g == s.g) kept then kept else snoc kept s) tail

-- ---- the neural CPU ----

-- | How many places the tactics CPU looks ahead from, by the thinking setting: as many as the
-- | setting up to the usual one, then two more for each step, up to `tacticDeepMax`.
deepOf :: Int -> Int
deepOf think = min tacticDeepMax (if think <= usualLooks then think else usualLooks + 2 * (think - usualLooks))

-- | The tactics CPU's rating: the network for wins and the one for chains, mixed by `share`
-- | of the latter. (At either end only the one is run.)
blended :: Number -> Array Number -> Number
blended share
  | share <= 0.0 = Tactics.netRate Preset.tacticsForWins
  | share >= 1.0 = Tactics.netRate Preset.tacticsForChains
  | otherwise = \f -> (1.0 - share) * Tactics.netRate Preset.tacticsForWins f + share * Tactics.netRate Preset.tacticsForChains f

-- How the neural CPU decides, from the outside in:
--   1. `neuralPlan` lists every placement of the falling pair (about 22 of them).
--   2. Each placement leaves a board. `features` turns it into 28 numbers, and `worth` rates
--      them: `prior` (a hand-made sense of a good board) plus what the network learned on top.
--   3. `outcome` = points earned at once + discount * worth of the board; a placement that
--      blocks the spawn point is a loss (`deathReward`).
--   4. Thinking settings (`Brain.think`): 0 takes the best `outcome`; from 1 the next pair is
--      looked at too for that many of the best placements (`looks`), with the teacher's rating
--      scaled by `teacherMix` added. `thinkBest` plays the teacher's own way.
--   5. While learning, with chance `Brain.explore` a random placement is taken instead.
--
-- Learning (`learn`) is temporal-difference: the network is nudged so that a board's
-- worth matches the reward it led to plus the discounted worth of the board after it.

-- | What the neural CPU plays with: the network, how often it tries a random placement instead
-- | (0 for serious play), and how hard it thinks (`thinkLight`, not ahead at all, to `thinkBest`).
type Brain = { net :: Net, explore :: Number, think :: Int }

-- | Whether it looks at the next pair too.
looksAhead :: Brain -> Boolean
looksAhead brain = brain.think > thinkLight

-- | What the neural CPU has learned so far and whether play teaches it more.
type Memory = { id :: Int, name :: String, net :: Net, games :: Int, learn :: Boolean }

-- | The brain to play a game with: it tries odd moves now and then only while learning.
brainOf :: Int -> Memory -> Brain
brainOf think m = { net: m.net, explore: if m.learn then learningExplore else 0.0, think }

-- | How many of the best-looking placements are looked into when thinking ahead: as many as
-- | the setting says, all of them at the most.
looks :: Int -> Int
looks think = min think (length moves)

-- | Points scaled so that an ordinary clear is worth about 1, up to `rewardMax`.
rewardOf :: Int -> Number
rewardOf pts = min rewardMax (toNumber pts / ordinaryClearPoints)

-- | The points that draw the choice: under 連鎖縛り a chain too short to send garbage
-- | counts for nothing, so the CPU would rather build on.
gain :: Int -> Result -> Number
gain minChain r = if r.chain >= minChain then rewardOf r.points else 0.0

-- | A network of the game's size that has learned nothing yet.
newNet :: Int -> Net
newNet seed = Net.init seed nFeatures hiddenUnits

-- | What a board is worth: the rough sense plus what the network has learned on top.
worth :: Net -> Array Number -> Number
worth net f = prior f + Net.forward net f

-- | What the best placement of pair `p` on grid `g` is worth to the network and to the
-- | teacher, both from one pass over the placements.
bestAfterBoth :: Int -> Net -> IGrid -> Pair -> { net :: Number, teacher :: Number }
bestAfterBoth minChain net g p = foldl (\best m -> case place g m p.a p.b of
  Nothing -> best
  Just r ->
    let f = features r
    in { net: max best.net (outcome minChain net r f), teacher: max best.teacher (teacherRate f r) }) { net: noRating, teacher: lostWorth } moves

-- | The value of ending up at `r`: points now plus the discounted worth of the board, or a loss.
outcome :: Int -> Net -> Result -> Array Number -> Number
outcome minChain net r f
  | blocked r.g = deathReward
  | otherwise = gain minChain r + discount * worth net f

-- | Choose a placement for the pair `cur` (`nx` follows it). When the brain looks ahead,
-- | the few best-looking placements are also tried against every placement of `nx`.
-- | `minChain` is the shortest chain that sends garbage (1 = no 連鎖縛り).
neuralPlan :: Int -> Brain -> IGrid -> Piece -> Pair -> Int -> AiPlan
neuralPlan minChain brain g0 cur nx seed
  -- the strongest setting plays the teacher's way (its own rating, two pairs deep) and
  -- leaves the network out; the features of what it chose are kept for learning
  | brain.think >= thinkBest =
      let
        p = teacherPlan g0 cur nx
      in p { feat = maybe [] features (place g0 { x: p.x, r: p.r } cur.a cur.b) }
  | otherwise =
      let
        options = placed g0 cur # map \o -> { m: o.m, r: o.r, f: o.f, v: outcome minChain brain.net o.r o.f }
        -- without looking ahead every placement is judged by `outcome` alone
        ahead = looksAhead brain
        candidates = if ahead then take (looks brain.think) (bestFirst _.v options) else options
        -- The score of a candidate once the next pair is taken into account: points now,
        -- plus the future as `boardShare` of this board's worth and `nextShare` of the best board
        -- the next pair could make from it, and the teacher's view of the same two steps.
        looked o
          | blocked o.r.g = o.v
          | otherwise =
              let after = bestAfterBoth minChain brain.net o.r.g nx
              in gain minChain o.r + discount * (boardShare * worth brain.net o.f + nextShare * after.net)
                + teacherMix * (teacherRate o.f o.r + teacherNextShare * after.teacher)
        scored = if ahead then map (\o -> o { v = looked o }) candidates else candidates
        -- two random numbers from the seed: whether to explore, and which placement to take
        Tuple s1 roll = nextRand seed
        Tuple _ pick = nextRand s1
        chosen
          | roll < brain.explore = options !! min (length options - 1) (floor (pick * toNumber (length options)))
          | otherwise = bestBy _.v scored
      in
        case chosen of
          Just o -> goTo quickPauseMs o.m o.f
          Nothing -> giveUp quickPauseMs cur

-- | Learn from one step of experience.
learn :: Number -> Experience -> Net -> Net
learn lr e net = Net.train lr net e.feat target
  where
  -- target = (reward + discounted worth of the next board) - prior: the network is trained
  -- only on what the rough sense `prior` leaves out, since `worth` adds the two together.
  -- A step with no next board (the game ended) has just the reward.
  target = (case e.next of
    Just f -> e.reward + discount * worth net f
    Nothing -> e.reward) - prior e.feat
