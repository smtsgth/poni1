-- | What a worker does, away from the page: it answers one request at a time
-- | (`Jelly.Protocol` says what can be asked and how it is written).
module Worker (main) where

import Prelude

import Data.Array (concatMap, length, (..))
import Data.Foldable (sum)
import Data.Int (toNumber)
import Data.Maybe (maybe)
import Effect (Effect)
import FFI.Worker as W
import Jelly.AI (classicPlan, neuralPlan)
import Jelly.Net (Net)
import Jelly.Protocol (Request(..), Tried, readRequest, writeLessons, writePlaced, writePlayed, writeTried)
import Jelly.Train (collectValues, playGame, scores)

main :: Effect Unit
main = W.onRequest \msg -> W.reply (maybe "" answer (readRequest msg))

answer :: Request -> String
answer = case _ of
  Place q ->
    let p = neuralPlan q.minChain { net: q.net, explore: q.explore, deep: true, think: q.think } q.grid q.cur q.nx q.seed
    in writePlaced { idx: q.idx, qi: q.qi, x: p.x, r: p.r, feat: p.feat }
  Read q ->
    let p = classicPlan q.minChain q.traits q.grid q.cur q.nx q.coming q.seed
    in writePlaced { idx: q.idx, qi: q.qi, x: p.x, r: p.r, feat: p.feat }
  Play q ->
    let done = playGame q.net q.explore q.rate q.players q.seed
    in writePlayed { scores: scores done, net: done.net }
  -- the teacher's own games on even seeds, the network's games (judged by the teacher) on odd ones
  Collect q -> writeLessons (collectValues (q.seed `mod` 2 == 1) q.net q.seed q.ms)
  Try net -> writeTried (trial net)

-- ---- trials ----

-- | How many fixed games a trial plays, each between `trialPlayers` CPUs.
trialGames :: Int
trialGames = 20

trialPlayers :: Int
trialPlayers = 2

-- | A trial uses fixed seeds (`trialSeed` plus a multiple of `trialSeedStep`), so networks
-- | are compared on the same games.
trialSeed :: Int
trialSeed = 900000

trialSeedStep :: Int
trialSeedStep = 31

-- | How a network does in the fixed games (nothing is learned in them).
trial :: Net -> Tried
trial net = { chain: mean _.maxChain, score: mean _.score }
  where
  boards = concatMap (\i -> (playGame net 0.0 0.0 trialPlayers (trialSeed + i * trialSeedStep)).boards) (1 .. trialGames)
  mean f = sum (map (toNumber <<< f) boards) / toNumber (length boards)
