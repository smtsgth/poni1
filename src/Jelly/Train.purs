-- | Games without a screen, which the neural CPU learns from: the rules are those of the game
-- | on screen (`Jelly.Logic.update`), run in fixed steps as fast as the machine allows. This is
-- | what the practice workers play.
-- |
-- |   * Self-play: neural CPUs that share one network play a battle and learn from every
-- |     step. A `SelfPlay` holds the boards, the network, the queue of pairs and the time, and
-- |     `tick` advances it; what `Jelly.Game` does with the events of a board is done here by
-- |     `react` (a learning event teaches the network, an attack sends garbage).
-- |   * The teacher's lessons: in a battle, `collectValues` notes what the teacher
-- |     (`Jelly.AI`) thinks each placement is worth, and `fitValues` teaches the network to
-- |     answer the same.
module Jelly.Train
  ( SelfPlay, newSelfPlay, playGame, tick, finished, scores
  , ValueSample, collectValues, fitValues, valueError
  ) where

import Prelude

import Data.Array (filter, find, foldl, length, mapMaybe, mapWithIndex, replicate, snoc, updateAt, (!!), (..))
import Data.Foldable (sum)
import Data.Int (floor, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs)
import Jelly.AI (Brain, learn, teacherWorth)
import Jelly.Config (alarmAt, fallMs, neuralLevel, noMinChain, ordinaryTraits, popMs, teacherLevel, thinkLight, thinkStrong)
import Jelly.Core (Board, Experience, Pair, pairFrom, randoms, spawnX, spawnY)
import Jelly.Logic (Env, Ev(..), newBoard, pairAt, resetBoard, update)
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Sim (at, features, moves, place, prior, toI)

-- ---- self-play ----

-- | Milliseconds of game time per step. Coarser than on screen, which makes training faster.
stepMs :: Number
stepMs = 50.0

-- | A battle is called off after this much game time.
limitMs :: Number
limitMs = 300000.0

-- | `n` pairs from a seed, the same for every board of a game (so a battle is fair).
pairsFrom :: Int -> Int -> Array Pair
pairsFrom seed n = map pairFrom (randoms seed n)

-- | How many pairs a battle has (far more than any battle uses).
battlePairs :: Int
battlePairs = 3000

-- | Keeps the random draws of the boards of a battle apart.
boardSeedStep :: Int
boardSeedStep = 977

-- | How many remembered steps are learned again with each new one, and the pattern
-- | that picks them.
replays :: Int
replays = 3

replayStride :: Int
replayStride = 7

replayOffset :: Int
replayOffset = 31

-- | A battle between two boards that share one network.
type SelfPlay =
  { boards :: Array Board
  , net :: Net
  , pairs :: Array Pair
  , elapsed :: Number
  , explore :: Number
  , deep :: Boolean
  , rate :: Number
  , memory :: Array Experience -- recent steps, replayed to learn from each more than once
  , seen :: Int
  }

-- | `players` neural CPUs (2 to 4), ready to play; `explore` is how often they try an odd move
-- | and `rate` the size of each learning step.
newSelfPlay :: Net -> Number -> Number -> Int -> Int -> SelfPlay
newSelfPlay net explore rate players = newBattle net explore rate false (replicate players neuralLevel)

-- | The surroundings of a game nobody watches: the original timings and CPUs, nothing drawn, no
-- | 連鎖縛り and the usual alarm (what is learned here is the same whatever is chosen for play).
headless :: Array Pair -> Int -> Number -> Brain -> Env
headless pairs players elapsed brain = { pairs, players, elapsed, brain: Just brain, styles: ordinaryTraits, quick: false, grid: false, pop: popMs, drop: fallMs, wait: 0.0, ask: false, minChain: noMinChain, alarm: alarmAt, chains: true, rivals: [] }

-- | A battle between CPUs of the given levels (the neural ones share the network).
-- | `deep` lets the neural ones look a pair ahead, as they do when playing for real.
newBattle :: Net -> Number -> Number -> Boolean -> Array Int -> Int -> SelfPlay
newBattle net explore rate deep levels seed = { boards, net, pairs, elapsed: 0.0, explore, deep, rate, memory: [], seen: 0 }
  where
  pairs = pairsFrom seed battlePairs
  env0 = headless pairs (length levels) 0.0 { net, explore, deep, think: if deep then thinkStrong else thinkLight }
  boards = mapWithIndex (\i lv -> (resetBoard env0 (newBoard i (Just lv) (seed + boardSeedStep * (i + 1)))).b) levels

-- | Play a whole self-play game and return how it ended.
playGame :: Net -> Number -> Number -> Int -> Int -> SelfPlay
playGame net explore rate players seed = go (newSelfPlay net explore rate players seed)
  where
  go s = if finished s then s else go (tick s)

finished :: SelfPlay -> Boolean
finished s = s.elapsed >= limitMs || length (filter _.alive s.boards) <= 1

scores :: SelfPlay -> Array Int
scores s = map _.score s.boards

-- | Advance every board by one step, learning from what they report.
-- | (The first spawn happens in `newBattle`, whose events are not needed.)
tick :: SelfPlay -> SelfPlay
tick s0 = (foldl stepBoard s0 (0 .. (length s0.boards - 1))) { elapsed = s0.elapsed + stepMs }

-- | One step of board `i` (if it still lives): update it, store it, handle its events.
stepBoard :: SelfPlay -> Int -> SelfPlay
stepBoard s i = case s.boards !! i of
  Just b | b.alive ->
    let
      env = headless s.pairs (length s.boards) s.elapsed { net: s.net, explore: s.explore, deep: s.deep, think: if s.deep then thinkStrong else thinkLight }
      st = update env stepMs b
    in
      foldl (react i) (s { boards = map (\o -> if o.idx == i then st.b else o) s.boards }) st.evs
  _ -> s

-- | What an event from board `i` does: teaches the network or sends garbage.
react :: Int -> SelfPlay -> Ev -> SelfPlay
react i s = case _ of
  EvLearn e -> remember e s
  EvAttack n -> case pickTarget i s of
    Just t -> s { boards = map (\o -> if o.idx == t then o { pending = o.pending + n } else if o.idx == i then o { target = t } else o) s.boards }
    Nothing -> s
  _ -> s

-- | Keep hitting the same rival while a chain lasts, else take turns among them.
pickTarget :: Int -> SelfPlay -> Maybe Int
pickTarget i s = case kept of
  Just t | chain > 1 -> Just t.idx
  _ -> map _.idx (rivals !! (floor (s.elapsed / stepMs) `mod` max 1 (length rivals)))
  where
  me = s.boards !! i
  chain = fromMaybe 0 (map _.chain me)
  rivals = filter (\o -> o.idx /= i && o.alive) s.boards
  kept = find (\o -> Just o.idx == map _.target me) rivals

-- | Learn from a new step and from `replays` remembered ones (picked by a fixed pattern), then
-- | remember the new one (replacing the oldest once `memoryMax` are kept).
remember :: Experience -> SelfPlay -> SelfPlay
remember e s = s { net = net, memory = memory, seen = s.seen + 1 }
  where
  old k = s.memory !! ((s.seen * replayStride + k * replayOffset) `mod` max 1 (length s.memory))
  again = mapMaybe old (1 .. replays)
  net = foldl (\n x -> learn s.rate x n) (learn s.rate e s.net) again
  memory = if length s.memory < memoryMax then snoc s.memory e else fromMaybe s.memory (updateAt (s.seen `mod` memoryMax) e s.memory)

-- | How many recent steps are remembered for replay.
memoryMax :: Int
memoryMax = 600

-- ---- lessons from the teacher ----

-- | One board that a placement could leave (its features), and what the teacher thinks it is
-- | worth, counting the best the next pair could do from there.
type ValueSample = { f :: Array Number, v :: Number }

-- | How often the network, playing for examples, strays onto a random placement.
straying :: Number
straying = 0.05

-- | The teacher's worths are kept within this of zero, the range they normally have (a board
-- | from which every next placement loses would be worth about -600000 and wreck the fit).
valueLimit :: Number
valueLimit = 10.0

-- | What the teacher thinks of every placement at every decision of a battle of `ms` that the
-- | teacher plays (`own` false) or that the network plays (`own` true, with a little
-- | exploration, so that it strays into positions of its own).
collectValues :: Boolean -> Net -> Int -> Number -> Array ValueSample
collectValues own net seed ms = go start (map (const 0) start.boards) []
  where
  start =
    if own then newBattle net straying 0.0 false [ neuralLevel, neuralLevel ] seed
    else newBattle (Net.init 1 1 1) 0.0 0.0 false [ teacherLevel, teacherLevel ] seed
  -- `seen` has the last pair of each board that was noted
  go s seen out
    | finished s || s.elapsed >= ms = out
    | otherwise =
        let
          s' = tick s
          noted = foldl (note s') { seen, out } s'.boards
        in
          go s' noted.seen noted.out
  note s acc b = case b.ai, b.cur of
    Just a, Just c | b.qi /= fromMaybe 0 (acc.seen !! b.idx) && a.tries == 0 ->
      let
        g0 = toI b.grid
        nx = pairAt s b.qi
        judge m = case place g0 m c.a c.b of
          Just res | at res.g spawnX spawnY < 0 ->
            let f = features res
            in Just { f, v: max (-valueLimit) (min valueLimit (teacherWorth f res nx)) }
          _ -> Nothing
      in
        { seen: fromMaybe acc.seen (updateAt b.idx b.qi acc.seen), out: acc.out <> mapMaybe judge moves }
    _, _ -> acc

-- | Teach the network, `passes` times over, to answer what the teacher thinks a board is worth
-- | (less the rough sense, which is added on its own).
fitValues :: Int -> Number -> Array ValueSample -> Net -> Net
fitValues passes lr samples net = foldl (\n _ -> foldl (\m x -> Net.train lr m x.f (x.v - prior x.f)) n samples) net (1 .. passes)

-- | How far, on average, the network's answer (with the rough sense) is from the teacher's
-- | worth of the same boards, in hundredths.
valueError :: Net -> Array ValueSample -> Int
valueError net samples
  | length samples == 0 = 0
  | otherwise = round (100.0 * sum (map (\x -> abs (x.v - prior x.f - Net.forward net x.f)) samples) / toNumber (length samples))
