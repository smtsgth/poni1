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
  ( Rival(..), Learner, SelfPlay, taught, newSelfPlay, playGame, tick, finished, scores
  , ValueSample, collectValues, fitValues, valueError
  ) where

import Prelude

import Data.Array (cons, filter, find, nubByEq, foldl, length, mapMaybe, mapWithIndex, replicate, snoc, (!!), (..))
import Data.Foldable (sum)
import Data.Identity (Identity(..))
import Data.Int (floor, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (unwrap)
import Data.Number (abs)
import Jelly.AI (Brain, learn, teacherWorth)
import Jelly.Config (Traits, alarmAt, battleLimitMs, battlePairs, boardSeedStep, fallMs, memoryMax, neuralLevel, noMinChain, ordinaryTraits, popMs, practiceStepMs, replayOffset, replayStride, replayedSteps, straying, styleSteps, teacherLevel, thinkLight, valueLimit)
import Jelly.Core (Board, Experience, Pair, pairFrom, randoms, setAt, toI)
import Jelly.Logic (Env, Ev(..), newBoard, pairAt, resetBoard, rivalsOf, send, targetOf, update)
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Sim (blocked, features, moves, place, prior)

-- ---- self-play ----

-- | `n` pairs from a seed, the same for every board of a game (so a battle is fair).
pairsFrom :: Int -> Int -> Array Pair
pairsFrom seed n = map pairFrom (randoms seed n)

-- | Who plays a board of practice besides the first: the learner itself (the same network,
-- | which learns from that board too), a hand-made CPU or the tactics one as it is set, or
-- | stored weights (their number), which learn from their own boards if `learns`.
data Rival
  = Itself
  | Hand { lv :: Int, traits :: Traits, style :: Int }
  | Weighted { id :: Int, net :: Net, learns :: Boolean }

-- | A network that is being taught, with what it remembers.
type Learner =
  { net :: Net
  , memory :: Array Experience -- recent steps, replayed to learn from each more than once
  , seen :: Int
  }

-- | A practice battle. The first board is the learner's.
type SelfPlay =
  { boards :: Array Board
  , seats :: Array Rival -- who plays each board
  , net :: Net
  , pairs :: Array Pair
  , elapsed :: Number
  , explore :: Number
  , rate :: Number
  , memory :: Array Experience -- recent steps, replayed to learn from each more than once
  , seen :: Int
  , others :: Array { id :: Int, learner :: Learner } -- rivals' weights that are taught too
  }

-- | The rivals' networks as they are after the game so far.
taught :: SelfPlay -> Array { id :: Int, net :: Net }
taught s = map (\o -> { id: o.id, net: o.learner.net }) s.others

-- | The learner against these rivals (1 to 3 of them), ready to play; `explore` is how often the
-- | learner's network tries an odd move and `rate` the size of each learning step.
newSelfPlay :: Net -> Number -> Number -> Array Rival -> Int -> SelfPlay
newSelfPlay net explore rate rivals = newBattle net explore rate (cons Itself rivals) neuralLevel

-- | The surroundings of a game nobody watches: the original timings and CPUs, nothing drawn, no
-- | 連鎖縛り and the usual alarm (what is learned here is the same whatever is chosen for play).
headless :: Array Pair -> Int -> Number -> Brain -> Env
headless pairs players elapsed brain =
  { pairs, players, elapsed, brain: Just brain, styles: ordinaryTraits, quick: false, grid: false
  , pop: popMs, drop: fallMs, wait: 0.0, ask: false, minChain: noMinChain, alarm: alarmAt, style: styleSteps, rivals: []
  }

-- | What the neural CPUs of a battle play with. They do not look ahead, which would take long.
sharedBrain :: forall r. { net :: Net, explore :: Number | r } -> Brain
sharedBrain { net, explore } = { net, explore, think: thinkLight }

-- | The surroundings of board `i`, by who plays it.
envAt :: forall r. { others :: Array { id :: Int, learner :: Learner }, seats :: Array Rival, boards :: Array Board, pairs :: Array Pair, elapsed :: Number, net :: Net, explore :: Number | r } -> Int -> Env
envAt s i = case s.seats !! i of
  Just (Hand h) -> (env (sharedBrain s))
    { styles = replicate (length ordinaryTraits) h.traits, style = h.style, rivals = rivalsOf i s.boards }
  Just (Weighted w) -> env case find (\o -> o.id == w.id) s.others of
    Just o -> sharedBrain { net: o.learner.net, explore: s.explore }
    Nothing -> sharedBrain { net: w.net, explore: 0.0 }
  _ -> env (sharedBrain s)
  where
  env = headless s.pairs (length s.seats) s.elapsed

-- | A battle between the given players; those that are not hand-made are boards of level
-- | `level` (the neural CPU, or the teacher).
newBattle :: Net -> Number -> Number -> Array Rival -> Int -> Int -> SelfPlay
newBattle net explore rate seats level seed =
  { boards, seats, net, pairs, elapsed: 0.0, explore, rate, memory: [], seen: 0, others }
  where
  -- (the same weights on two boards are one learner)
  others = nubByEq (\a b -> a.id == b.id) (mapMaybe learning seats)
  learning = case _ of
    Weighted w | w.learns -> Just { id: w.id, learner: { net: w.net, memory: [], seen: 0 } }
    _ -> Nothing
  pairs = pairsFrom seed battlePairs
  empty = mapWithIndex (\i seat -> newBoard i (Just (levelOf seat)) (seed + boardSeedStep * (i + 1))) seats
  levelOf = case _ of
    Hand h -> h.lv
    _ -> level
  boards = mapWithIndex (\i b -> (resetBoard (envAt { others, seats, boards: empty, pairs, elapsed: 0.0, net, explore } i) b).b) empty

-- | Play a whole self-play game and return how it ended.
playGame :: Net -> Number -> Number -> Array Rival -> Int -> SelfPlay
playGame net explore rate rivals seed = go (newSelfPlay net explore rate rivals seed)
  where
  go s = if finished s then s else go (tick s)

-- | Whether a battle is over: one board is left, or its time is up.
finished :: SelfPlay -> Boolean
finished s = s.elapsed >= battleLimitMs || length (filter _.alive s.boards) <= 1

-- | The points of each board.
scores :: SelfPlay -> Array Int
scores s = map _.score s.boards

-- | Advance every board by one step, learning from what they report.
-- | (The first spawn happens in `newBattle`, whose events are not needed.)
tick :: SelfPlay -> SelfPlay
tick s0 = (foldl stepBoard s0 (0 .. (length s0.boards - 1))) { elapsed = s0.elapsed + practiceStepMs }

-- | One step of board `i` (if it still lives): update it, store it, handle its events.
stepBoard :: SelfPlay -> Int -> SelfPlay
stepBoard s i = case s.boards !! i of
  Just b | b.alive ->
    let
      st = update (envAt s i) practiceStepMs b
    in
      foldl (react i) (s { boards = setAt i st.b s.boards }) st.evs
  _ -> s

-- | What an event from board `i` does: teaches the network or sends garbage.
react :: Int -> SelfPlay -> Ev -> SelfPlay
react i s = case _ of
  -- (a network is taught only by the boards that play with it)
  EvLearn e -> case s.seats !! i of
    Just Itself ->
      let l = remember s.rate e { net: s.net, memory: s.memory, seen: s.seen }
      in s { net = l.net, memory = l.memory, seen = l.seen }
    Just (Weighted w) -> s { others = map (\o -> if o.id == w.id then o { learner = remember s.rate e o.learner } else o) s.others }
    _ -> s
  EvAttack n -> maybe s (\to -> s { boards = send i to n s.boards }) (unwrap (targetOf inTurn i s.boards))
  _ -> s
  where
  -- the rivals by turns, as time passes (drawing one would take a random number)
  inTurn rivals = Identity (floor (s.elapsed / practiceStepMs) `mod` rivals)

-- | Learn from a new step and from `replayedSteps` remembered ones (picked by a fixed pattern), then
-- | remember the new one (replacing the oldest once `memoryMax` are kept).
remember :: Number -> Experience -> Learner -> Learner
remember rate e s = { net, memory, seen: s.seen + 1 }
  where
  -- a remembered step, by strides that spread over the whole memory
  old k = s.memory !! ((s.seen * replayStride + k * replayOffset) `mod` max 1 (length s.memory))
  again = mapMaybe old (1 .. replayedSteps)
  -- learn the new step first, then the old ones again, so that they are not forgotten
  net = foldl (\n x -> learn rate x n) (learn rate e s.net) again
  memory = if length s.memory < memoryMax then snoc s.memory e else setAt (s.seen `mod` memoryMax) e s.memory

-- ---- lessons from the teacher ----

-- | One board that a placement could leave (its features), and what the teacher thinks it is
-- | worth, counting the best the next pair could do from there.
type ValueSample = { f :: Array Number, v :: Number }

-- | What the teacher thinks of every placement at every decision of a battle of `ms` that the
-- | teacher plays (`own` false) or that the network plays (`own` true, with a little
-- | exploration, so that it strays into positions of its own).
collectValues :: Boolean -> Net -> Int -> Number -> Array ValueSample
collectValues own net seed ms = go start (map (const 0) start.boards) []
  where
  start =
    if own then newBattle net straying 0.0 [ Itself, Itself ] neuralLevel seed
    else newBattle (Net.init 1 1 1) 0.0 0.0 [ Itself, Itself ] teacherLevel seed
  -- `seen` has the last pair of each board that was noted
  go s seen out
    | finished s || s.elapsed >= ms = out
    | otherwise =
        let
          -- one step of the battle, then a look at every board that has just taken a pair
          s' = tick s
          noted = foldl (note s') { seen, out } s'.boards
        in
          go s' noted.seen noted.out
  note s acc b = case b.ai, b.cur of
    Just a, Just c | b.qi /= fromMaybe 0 (acc.seen !! b.idx) && a.tries == 0 ->
      let
        -- the choice as the teacher faces it: every place for this pair, each with the board it
        -- leaves and what it is worth (kept within limits); lost ones teach nothing
        g0 = toI b.grid
        nx = pairAt s b.qi
        judge m = case place g0 m c.a c.b of
          Just res | not (blocked res.g) ->
            let f = features res
            in Just { f, v: max (-valueLimit) (min valueLimit (teacherWorth f res nx)) }
          _ -> Nothing
      in
        -- (this pair is noted now, and not again while it falls)
        { seen: setAt b.idx b.qi acc.seen, out: acc.out <> mapMaybe judge moves }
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
