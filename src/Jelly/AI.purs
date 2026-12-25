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
  ( plan, counter, traits
  -- the teacher
  , teacherWorth
  -- the neural CPU
  , Brain, Memory, brainOf, newNet, neuralPlan, learn, learnRate, rewardOf, deathReward
  -- the tactics
  , tactical, tacticPlan, classicPlan
  ) where

import Prelude

import Data.Array (all, concatMap, filter, foldl, length, null, snoc, sortBy, take, (!!), (..), mapMaybe, uncons)
import Data.Foldable (maximum, minimum, sum)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Jelly.Config (Traits, buildWorth, deepAim, lookBeam, lookRoots, lostWorth, maxTries, neuralLevel, nextTallFrom, nextTallPenalty, noRating, ordinaryClearPoints, quickPauseMs, sideLinkWorth, spawnTallFrom, spawnTallPenalty, stackLinkWorth, strongLevel, strongTraits, tacticLevel, tacticLooks, tacticMix, tacticNoiseScale, tacticOrdinaryLooks, tallFrom, tallPenalty, teacherLevel, thinkBest, thinkLight, thinkStrong)
import Jelly.Core (AiPlan, Experience, Grid, Pair, Piece, cols, dxOf, firstRow, garb, nextRand, rows, spawnX, spawnY)
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Preset as Preset
import Jelly.Sim (IGrid, Move, Result, at, features, heights, longestSeed, moves, nFeatures, place, prior, seedChainAt, seedWaysAt, spawnFullAt, tallestAt, toI)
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
tacticPlan :: forall r. { brain :: Maybe Brain, styles :: Array Traits, chains :: Boolean | r } -> Int -> Tactics.Sight -> Tactics.Hand -> Pair -> Pair -> Int -> Maybe { x :: Int, r :: Int }
tacticPlan env lv sight hand pr nx seed = Tactics.plan how sight hand pr nx seed
  where
  tr = traits env.styles lv
  how
    | lv == tacticLevel =
        { rate: Tactics.netRate (if env.chains then Preset.tacticsForChains else Preset.tacticsForWins)
        , deep: fromMaybe 0 (tacticLooks !! maybe thinkLight _.think env.brain)
        , mix: tacticMix
        , noise: 0.0
        }
    | otherwise =
        { rate: Tactics.linearRate Preset.tacticWeights
        , deep: if tr.depth > 0 then tacticOrdinaryLooks else 0
        , mix: tacticMix
        , noise: tr.noise / tacticNoiseScale
        }

-- | A cleared point counts above any number of jellies left (`counter`).
counterPointWeight :: Int
counterPointWeight = 100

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
  value r = r.points * counterPointWeight - length (filter (_ >= 0) r.g)
  better best m = case place g m cur.a cur.b of
    Just res | clears res && reach m && maybe true (\b -> value res > value b.res) best -> Just { m, res }
    _ -> best

-- ---- the hand-made CPUs (besides `Traits` and the board measures in `Jelly.Config`) ----

-- | A placement judged: the grid left, its value and the chain it made, and the parts of
-- | the value: what was cleared, the neighbours and the height.
type Judged = { g :: IGrid, v :: Number, chain :: Int, pops :: Number, links :: Number, low :: Number }

-- | A chain worth going for scores its length squared times this, plus `clearedWorth`
-- | for each jelly it clears.
chainWorth :: Int
chainWorth = 160

clearedWorth :: Int
clearedWorth = 4

-- | A shorter pop is worth this in danger (or to a CPU that pops whatever it can), and costs
-- | otherwise.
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

-- | How much the board a placement leaves counts beside the best the next pair could do
-- | from it (when the CPU reads ahead).
classicBoardShare :: Number
classicBoardShare = 0.5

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
      hs = heights g
      h x = fromMaybe 0 (hs !! x)
      chainV
        | r.chain >= wanted = toNumber (r.chain * r.chain * chainWorth + r.cleared * clearedWorth)
        | r.chain >= 1 = if danger || (tr.aim <= 1 && reach == 0) then popInDangerWorth else shortPopCost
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
      -- what has been built up and not yet set off
      built
        | reach == 0 = 0.0
        | otherwise = let n = longestSeed g in toNumber (n * n * reach) * buildWorth
      pops = chainV + dangerV + built
      linked = toNumber links * tr.links
      height = toNumber (tall + centre + spread) * tr.low
      v = pops + linked - height
    in
      { g, v: if at g spawnX spawnY >= 0 then lostWorth else v, chain: r.chain, pops, links: linked, low: height }

-- | The hand-made CPUs: rate each placement by rules of thumb and, unless something pops,
-- | the best that the pairs ahead (`coming`, the next one first) could do afterwards, as
-- | far as `Traits.depth`; `noise` is added so that weaker CPUs err.
classicPlan :: Int -> Traits -> IGrid -> Piece -> Pair -> Array Pair -> Int -> AiPlan
classicPlan minChain tr g0 cur nx coming seed =
  let
    danger = tr.danger > 0 && (fromMaybe 0 (heights g0 !! spawnX)) >= tr.danger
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
              judged = mapMaybe (\m -> judge tr minChain danger g m p.a p.b) moves
              promising = take lookBeam (sortBy (comparing (negate <<< weigh)) judged)
            in
              foldl (\b o -> max b (onward o tail)) noRating promising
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
      else map (\p -> p { v = rated ahead p.n p.o }) (take lookRoots (sortBy (comparing (negate <<< _.v)) places))
    res = foldl (\b p -> if p.v > b.best then { best: p.v, m: Just p.m } else b) { best: noRating, m: Nothing } finalists
  in
    case res.m of
      Just m -> { x: m.x, r: m.r, t: -tr.delay, tries: 0, feat: [], presses: 0, seen: 0 }
      Nothing -> { x: cur.x, r: cur.r, t: -tr.delay, tries: maxTries, feat: [], presses: 0, seen: 0 }

-- ---- the teacher: a hand-made CPU that aims for long chains ----

-- | What the teacher thinks of the board that placement `r` leaves, given its `features`:
-- | small pops made too early are held against it.
teacherRate :: Array Number -> Result -> Number
teacherRate f r
  | at r.g spawnX spawnY >= 0 = lostWorth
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

-- | A pop counts as worth doing only from a chain of this many (or when in danger);
-- | smaller early pops are penalised by `shortChainCost` per missing link, so the teacher
-- | waits and builds. 6 gave chains of about 6, 8 gives about 7 in 120-second games.
longChain :: Int
longChain = 8

shortChainCost :: Number
shortChainCost = 0.6

-- | The tallest column counts as dangerous above this share of the visible rows.
tallDanger :: Number
tallDanger = 0.7

-- | Reward (x feature 24) for a board where one more jelly could start a long chain.
seedWeight :: Number
seedWeight = 3.0

-- | Reward (x feature 25) for the number of ways such a chain could be started.
waysWeight :: Number
waysWeight = 1.0

-- | What a placement is worth to the teacher once the next pair `nx` is taken into account:
-- | the rating of the board plus, discounted, the best that `nx` could do from there.
teacherWorth :: Array Number -> Result -> Pair -> Number
teacherWorth f r nx
  | at r.g spawnX spawnY >= 0 = teacherRate f r
  | otherwise = teacherRate f r + teacherNextShare * teacherBest r.g nx

-- | How much the best the next pair could do counts, against the rating of the board itself.
teacherNextShare :: Number
teacherNextShare = 0.6

-- | The best rating over every placement of a pair on a grid.
teacherBest :: IGrid -> Pair -> Number
teacherBest g p = foldl (\b m -> case place g m p.a p.b of
  Nothing -> b
  Just r -> max b (teacherRate (features r) r)) lostWorth moves

-- | How many of the best-rated placements are also looked into with the next pair
-- | (the rest are not worth the time).
beam :: Int
beam = 4

-- | The teacher's choice: the placement worth the most (`teacherWorth`) among those whose
-- | board it rates best.
teacherPlan :: IGrid -> Piece -> Pair -> AiPlan
teacherPlan g0 cur nx =
  let
    options = foldl (\acc m -> case place g0 m cur.a cur.b of
      Nothing -> acc
      Just r ->
        let
          f = features r
        in snoc acc { m, r, f, v0: teacherRate f r }) [] moves
    -- the rating that the `beam`-th best placement has: worse ones are left out
    cut = fromMaybe lostWorth (map _.v0 (sortBy (comparing (negate <<< _.v0)) options !! (beam - 1)))
    pick best o
      | o.v0 < cut = best
      | otherwise =
          let v = teacherWorth o.f o.r nx
          in case best of
            Just b | b.v >= v -> best
            _ -> Just { m: o.m, v }
  in
    case foldl pick Nothing options of
      Just b -> { x: b.m.x, r: b.m.r, t: -quickPauseMs, tries: 0, feat: [], presses: 0, seen: 0 }
      Nothing -> { x: cur.x, r: cur.r, t: -quickPauseMs, tries: maxTries, feat: [], presses: 0, seen: 0 }

-- ---- the neural CPU ----

-- How the neural CPU decides, from the outside in:
--   1. `neuralPlan` lists every placement of the falling pair (about 22 of them).
--   2. Each placement leaves a board. `features` turns it into 28 numbers, and `worth` rates
--      them: `prior` (a hand-made sense of a good board) plus what the network learned on top.
--   3. `outcome` = points earned at once + discount * worth of the board; a placement that
--      blocks the spawn point is a loss (`deathReward`).
--   4. Thinking settings (`Brain.think`): 0 takes the best `outcome`; 1/2/3 also look at the
--      next pair for the best 4/6/22 placements (`looks`) and add the teacher's rating
--      scaled by `teacherMix`.
--   5. While learning, with chance `Brain.explore` a random placement is taken instead.
--
-- Learning (`learn`) is temporal-difference: the network is nudged so that a board's
-- worth matches the reward it led to plus the discounted worth of the board after it.

-- | What the neural CPU plays with: the network, how often it tries a random
-- | placement instead (0 for serious play), and whether it looks one pair ahead.
type Brain = { net :: Net, explore :: Number, deep :: Boolean, think :: Int }

-- | What the neural CPU has learned so far and whether play teaches it more.
type Memory = { id :: Int, name :: String, net :: Net, games :: Int, learn :: Boolean }

-- | The brain to play a game with: it tries odd moves now and then only while learning.
brainOf :: Int -> Memory -> Brain
brainOf think m = { net: m.net, explore: if m.learn then learningExplore else 0.0, deep: true, think }

-- | How often a CPU that is still learning tries a random placement.
learningExplore :: Number
learningExplore = 0.03

-- | Size of each learning step.
learnRate :: Number
learnRate = 0.02

-- | How much the teacher's rating of a placement (`teacherRate`) counts, added
-- | to the network's own, when the CPU looks a pair ahead and is set to think hard.
teacherMix :: Number
teacherMix = 4.0

-- | How many of the best-looking placements are looked into when thinking ahead: the
-- | usual setting takes `usualLooks` and adds the teacher's rating, the strong one
-- | `strongLooks` and the strongest all of them.
-- | The light setting does not look ahead at all.
looks :: Int -> Int
looks think = if think >= thinkBest then length moves else if think >= thinkStrong then strongLooks else usualLooks

usualLooks :: Int
usualLooks = 4

strongLooks :: Int
strongLooks = 6

-- | Looking ahead, a board's worth and the best board the next pair could make from it
-- | share the future between them.
boardShare :: Number
boardShare = 0.5

nextShare :: Number
nextShare = 0.5

-- | How much the future counts for compared with points now.
discount :: Number
discount = 0.95

-- | Points scaled so that an ordinary clear is worth about 1, up to `rewardMax`.
rewardOf :: Int -> Number
rewardOf pts = min rewardMax (toNumber pts / ordinaryClearPoints)

rewardMax :: Number
rewardMax = 6.0

-- | The points that draw the choice: under 連鎖縛り a chain too short to send garbage
-- | counts for nothing, so the CPU would rather build on.
gain :: Int -> Result -> Number
gain minChain r = if r.chain >= minChain then rewardOf r.points else 0.0

-- | What running out of room is worth.
deathReward :: Number
deathReward = -3.0

hiddenUnits :: Int
hiddenUnits = 16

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
  | at r.g spawnX spawnY >= 0 = deathReward
  | otherwise = gain minChain r + discount * worth net f

-- | Choose a placement for the pair `cur` (`nx` follows it). With `deep`, the few
-- | best-looking placements are also tried against every placement of `nx`.
-- | `minChain` is the shortest chain that sends garbage (1 = no 連鎖縛り).
neuralPlan :: Int -> Brain -> IGrid -> Piece -> Pair -> Int -> AiPlan
neuralPlan minChain brain g0 cur nx seed
  -- the strongest setting plays the teacher's way (its own rating, two pairs deep) and
  -- leaves the network out; the features of what it chose are kept for learning
  | brain.deep && brain.think >= thinkBest =
      let
        p = teacherPlan g0 cur nx
        feat = case place g0 { x: p.x, r: p.r } cur.a cur.b of
          Just r -> features r
          Nothing -> []
      in p { feat = feat }
  | otherwise =
  let
    options = foldl (\acc m -> case place g0 m cur.a cur.b of
      Nothing -> acc
      Just r ->
        let f = features r
        in snoc acc { m, v: outcome minChain brain.net r f, f, r }) [] moves
    -- `ahead` is false for the light setting (and for learning games without `deep`):
    -- every placement is then judged by `outcome` alone.
    ahead = brain.deep && brain.think > thinkLight
    candidates = if ahead then take (looks brain.think) (sortBy (comparing (negate <<< _.v)) options) else options
    -- The score of a candidate once the next pair is taken into account: points now,
    -- plus the future as `boardShare` of this board's worth and `nextShare` of the best board
    -- the next pair could make from it; with thinking on, the teacher's view of the same two steps.
    looked o
      | at o.r.g spawnX spawnY >= 0 = o.v
      | otherwise =
          let after = bestAfterBoth minChain brain.net o.r.g nx
          in gain minChain o.r + discount * (boardShare * worth brain.net o.f + nextShare * after.net)
            + (if brain.think > thinkLight then teacherMix * (teacherRate o.f o.r + teacherNextShare * after.teacher) else 0.0)
    scored = if ahead then map (\o -> o { v = looked o }) candidates else candidates
    -- worse than any real placement, so any option beats it
    none = { m: { x: cur.x, r: cur.r }, v: noRating, f: [], r: { g: [], chain: 0, cleared: 0, points: 0, groups: [] } }
    best = foldl (\b o -> if o.v > b.v then o else b) none scored
    -- two random numbers from the seed: whether to explore, and which placement to take
    Tuple s1 roll = nextRand seed
    Tuple _ pick = nextRand s1
    chosen =
      if roll < brain.explore && length options > 0
        then fromMaybe best (options !! min (length options - 1) (floor (pick * toNumber (length options))))
        else best
  in
    -- `maxTries` marks "no placement fits"; the caller then just drops the pair where it is
    if length options == 0 then { x: cur.x, r: cur.r, t: -quickPauseMs, tries: maxTries, feat: [], presses: 0, seen: 0 }
    else { x: chosen.m.x, r: chosen.m.r, t: -quickPauseMs, tries: 0, feat: chosen.f, presses: 0, seen: 0 }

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
