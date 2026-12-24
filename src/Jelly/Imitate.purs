-- | ## How the imitation works
-- |
-- |   * `collect`: two teachers play; at every new pair, the features of the board each
-- |     placement would leave are noted, along with which placement the teacher took.
-- |     That is one `Sample` (the teacher's choice is the "right answer").
-- |   * `lesson`/`fit`: the network's rating (`prior` + network) of the options is turned
-- |     into probabilities (softmax); the gradient pushes the chosen one up and the others
-- |     down. It works on the network's own output, so it keeps the hand-made `prior`.
-- |   * `agreement`: how often the network, picking the best-rated option, would match the
-- |     teacher. Shown while learning.
-- |
-- | Learning from a teacher: the chain-building hand-made CPU plays, and the network
-- | is taught to rate the board the teacher chose above the boards it passed over.
module Jelly.Imitate (Sample, ValueSample, collect, collectOwn, collectValues, fitValues, valueError, fit, lesson, agreement) where

import Prelude

import Data.Array (filter, foldl, length, mapWithIndex, snoc, (!!), (..))
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Int (round, toNumber)
import Data.Number (exp)
import Jelly.AI.Teacher as Teacher
import Jelly.AI.Features (features, prior)
import Jelly.AI.Sim (at, moves, place, toI)
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Config (lostWorth, neuralLevel, noRating, teacherLevel)
import Jelly.Core (Board, Piece, spawnX, spawnY)
import Jelly.Train (SelfPlay, finished, newBattle, tick)

-- | One decision of the teacher: the features of the board each placement would
-- | leave, and which of them it took.
type Sample = { options :: Array (Array Number), pick :: Int }

-- | One board a placement could leave (its features) and what the teacher thinks it is worth,
-- | counting the best the next pair could do from there.
type ValueSample = { f :: Array Number, v :: Number }

-- | How sharply the ratings are compared: the larger, the more a wrong order is punished.
sharpness :: Number
sharpness = 4.0

-- | How often the network, playing for examples, strays onto a random placement.
straying :: Number
straying = 0.05

-- | The teacher's worths are kept within this of zero.
valueLimit :: Number
valueLimit = 10.0

-- | Let two teachers play for `ms` of game time (or until one loses) and note each
-- | decision they make.
collect :: Int -> Number -> Array Sample
collect seed ms = gather (newBattle (Net.init 1 1 1) 0.0 0.0 false [ teacherLevel, teacherLevel ] seed) ms (\_ _ _ a -> { x: a.x, r: a.r })

-- | The same, but the boards are played by the neural network itself (with a little random
-- | exploration, so that it strays into positions of its own), while the *teacher* says what it
-- | would have placed at each of them. Learning from these answers fixes what imitation of the
-- | teacher's own play cannot: the mistakes the network makes once it is off the teacher's path.
collectOwn :: Net -> Int -> Number -> Array Sample
collectOwn net seed ms = gather (newBattle net straying 0.0 false [ neuralLevel, neuralLevel ] seed) ms \s b c _ ->
  let
    nx = fromMaybe { a: 0, b: 0 } (s.pairs !! b.qi)
    p = Teacher.planOn (toI b.grid) c nx 0
  in { x: p.x, r: p.r }

-- | Play a battle for `ms` and note every decision: the features of the board each placement
-- | would leave, and which one `label` names (given the battle, the board, its pair and the
-- | plan its own player made).
gather :: SelfPlay -> Number -> (SelfPlay -> Board -> Piece -> { x :: Int, r :: Int, t :: Number, tries :: Int, feat :: Array Number } -> { x :: Int, r :: Int }) -> Array Sample
gather start ms label = go start [ 0, 0 ] []
  where
  go s seen out
    | finished s || s.elapsed >= ms = out
    | otherwise =
        let
          s' = tick s
          step acc b = case b.ai, b.cur of
            Just a, Just c | b.qi /= fromMaybe 0 (seen !! b.idx) && a.tries == 0 ->
              let
                g0 = toI b.grid
                want = label s' b c a
                legal = foldl (\xs m -> case place g0 m c.a c.b of
                  Just res -> snoc xs { m, f: features res }
                  Nothing -> xs) [] moves
                pick = foldl (\acc' (Tuple' k o) -> if o.m.x == want.x && o.m.r == want.r then k else acc') 0 (mapWithIndex Tuple' legal)
              in
                { seen: setAt b.idx b.qi acc.seen, out: if length legal > 1 then snoc acc.out { options: map _.f legal, pick } else acc.out }
            _, _ -> acc
          acc2 = foldl step { seen, out } s'.boards
        in
          go s' acc2.seen acc2.out
  setAt i v xs = mapWithIndex (\k x -> if k == i then v else x) xs

data Tuple' a b = Tuple' a b

-- | One teaching step on a decision: raise the rating of the chosen board and lower
-- | the others, in proportion to how wrong the current ratings are (softmax).
lesson :: Number -> Net -> Sample -> Net
lesson lr net smp = Net.descend lr net (mapWithIndex bump smp.options)
  where
  scores n = map (\f -> prior f + Net.forward n f) smp.options
  weights =
    let
      ss = map (_ * sharpness) (scores net)
      top = foldl max noRating ss
      es = map (\v -> exp (v - top)) ss
      total = sum es
    in map (_ / total) es
  bump i f =
    let
      p = fromMaybe 0.0 (weights !! i)
      y = if i == smp.pick then 1.0 else 0.0
    in Net.gradient net f (sharpness * (p - y))

-- | Teach from every decision, `passes` times over.
fit :: Int -> Number -> Array Sample -> Net -> Net
fit passes lr samples net = foldl (\n _ -> foldl (lesson lr) n samples) net (1 .. passes)

-- | How often (in percent) the network, rating each placement as it does now, would
-- | have taken the placement the teacher took.
agreement :: Net -> Array Sample -> Int
agreement net samples
  | length samples == 0 = 0
  | otherwise = round (100.0 * toNumber (length (filter matches samples)) / toNumber (length samples))
  where
  matches smp = best smp == smp.pick
  best smp = _.k (foldl (\top (Tuple' k f) -> let v = prior f + Net.forward net f in if v > top.v then { k, v } else top) { k: 0, v: noRating } (mapWithIndex Tuple' smp.options))

-- | (A board from which every next placement loses would be worth about -600000; worths are
-- | kept within `valueLimit`, the range the teacher's rating normally has, so they do not wreck the fit.)
-- | The teacher's own worth of every placement at every decision of a battle that the
-- | teacher plays (`own` false) or that the network plays (`own` true, with a little
-- | exploration, so that it strays into positions of its own).
collectValues :: Boolean -> Net -> Int -> Number -> Array ValueSample
collectValues own net seed ms = go start [ 0, 0 ] []
  where
  start = if own then newBattle net straying 0.0 false [ neuralLevel, neuralLevel ] seed
          else newBattle (Net.init 1 1 1) 0.0 0.0 false [ teacherLevel, teacherLevel ] seed
  go s seen out
    | finished s || s.elapsed >= ms = out
    | otherwise =
        let
          s' = tick s
          step acc b = case b.ai, b.cur of
            Just a, Just c | b.qi /= fromMaybe 0 (seen !! b.idx) && a.tries == 0 ->
              let
                g0 = toI b.grid
                nx = fromMaybe { a: 0, b: 0 } (s'.pairs !! b.qi)
                vals = foldl (\xs m -> case place g0 m c.a c.b of
                  Just res | at res.g spawnX spawnY < 0 ->
                    let
                      f = features res
                      later = foldl (\best m2 -> case place res.g m2 nx.a nx.b of
                        Just r2 -> max best (Teacher.rateWith (features r2) r2)
                        Nothing -> best) lostWorth moves
                    in snoc xs { f, v: max (-valueLimit) (min valueLimit (Teacher.rateWith f res + Teacher.nextWeight * later)) }
                  _ -> xs) [] moves
              in
                { seen: setAt b.idx b.qi acc.seen, out: acc.out <> vals }
            _, _ -> acc
          acc2 = foldl step { seen, out } s'.boards
        in
          go s' acc2.seen acc2.out
  setAt i v xs = mapWithIndex (\k x -> if k == i then v else x) xs

-- | Teach the network, `passes` times over, to answer what the teacher thinks a board is worth
-- | (less the rough sense, which is added on its own).
fitValues :: Int -> Number -> Array ValueSample -> Net -> Net
fitValues passes lr samples net = foldl (\n _ -> foldl (\m x -> Net.train lr m x.f (x.v - prior x.f)) n samples) net (1 .. passes)

-- | How far, on average, the network's answer (with the rough sense) is from the teacher's
-- | worth of the same boards, in hundredths.
valueError :: Net -> Array ValueSample -> Int
valueError net samples
  | length samples == 0 = 0
  | otherwise = round (100.0 * sum (map (\x -> abs' (x.v - prior x.f - Net.forward net x.f)) samples) / toNumber (length samples))
  where
  abs' v = if v < 0.0 then -v else v
