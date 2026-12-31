-- | What a worker does, away from the page: it answers one request at a time
-- | (`Jelly.Protocol` says what can be asked and how it is written).
module Worker (main) where

import Prelude

import Data.Array (concatMap, length, replicate, (..))
import Data.Foldable (sum)
import Data.Int (toNumber)
import Data.Maybe (maybe)
import Effect (Effect)
import FFI.Worker as W
import Jelly.AI (classicPlan, deepPlan, neuralPlan)
import Jelly.Config (trialGames, trialPlayers, trialSeed, trialSeedStep)
import Jelly.Core (AiPlan)
import Jelly.Net (Net)
import Jelly.Protocol (Request(..), Tried, readRequest, writeLessons, writePlaced, writePlayed, writeTried)
import Jelly.Train (Rival(..), collectValues, playGame, scores, taught)

-- | Answer every message; one that cannot be read gets an empty answer, so that the page does
-- | not wait.
main :: Effect Unit
main = W.onRequest \msg -> W.reply (maybe "" answer (readRequest msg))

-- | Do what a request asks and write the answer.
answer :: Request -> String
answer = case _ of
  Place q ->
    placed q (neuralPlan q.minChain { net: q.net, explore: q.explore, think: q.think } q.grid q.cur q.nx q.seed)
  Read q ->
    placed q (classicPlan q.minChain q.traits q.grid q.cur q.nx q.coming q.seed)
  Search q -> placed q (deepPlan q.minChain q.grid q.cur q.later)
  Play q ->
    let done = playGame q.net q.explore q.rate q.rivals q.seed
    in writePlayed { scores: scores done, net: done.net, others: taught done }
  -- the teacher's own games on even seeds, the network's games (judged by the teacher) on odd ones
  Collect q -> writeLessons (collectValues (q.seed `mod` 2 == 1) q.net q.seed q.ms)
  Try net -> writeTried (trial net)
  where
  placed :: forall r. { idx :: Int, qi :: Int | r } -> AiPlan -> String
  placed q p = writePlaced { idx: q.idx, qi: q.qi, x: p.x, r: p.r, feat: p.feat }

-- ---- trials ----

-- | How a network does in the fixed games (nothing is learned in them).
trial :: Net -> Tried
trial net = { chain: mean _.maxChain, score: mean _.score }
  where
  boards = concatMap (\i -> (playGame net 0.0 0.0 (replicate (trialPlayers - 1) Itself) (trialSeed + i * trialSeedStep)).boards) (1 .. trialGames)
  mean f = sum (map (toNumber <<< f) boards) / toNumber (length boards)
