-- | The practice worker: plays one self-play game per request, away from the page.
-- | A request is "players;explore;rate;seed;network", the reply "scores;network".
-- | A request "I;seed;ms;network" lets teachers play and teaches the network from them; the reply is "decisions;network".
-- | A request "E;network" asks for a trial instead: the reply is "chain;score", the
-- | longest chain and the score averaged over a few fixed games (nothing is learned).
module Worker (main) where

import Prelude

import Data.Array (concatMap, length, (..))
import Data.Foldable (sum)
import Data.Int (fromString, toNumber)
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Effect (Effect)
import FFI.Worker as W
import Jelly.Net as Net
import Jelly.Imitate (collect, fit)
import Jelly.Train (playGame, scores)

-- | How hard one worker's imitation game teaches: passes over its decisions and step size.
imitatePasses :: Int
imitatePasses = 2

imitateRate :: Number
imitateRate = 0.002

-- | How many fixed games a trial plays.
trialGames :: Int
trialGames = 20

main :: Effect Unit
main = W.onRequest \msg -> case split (Pattern ";") msg of
  [ "I", seed, ms, text ]
    | Just s <- fromString seed
    , Just t <- Number.fromString ms
    , Just net <- Net.fromBase64 text ->
        let
          samples = collect s t
        in W.reply (show (length samples) <> ";" <> Net.toBase64 (fit imitatePasses imitateRate samples net))
  [ "E", text ] | Just net <- Net.fromBase64 text ->
    let
      boards = concatMap (\i -> (playGame net 0.0 0.0 2 (900000 + i * 31)).boards) (1 .. trialGames)
      mean f = sum (map f boards) / toNumber (length boards)
    in W.reply (show (mean (toNumber <<< _.maxChain)) <> ";" <> show (mean (toNumber <<< _.score)))
  [ players, explore, rate, seed, text ]
    | Just p <- fromString players
    , Just e <- Number.fromString explore
    , Just r <- Number.fromString rate
    , Just s <- fromString seed
    , Just net <- Net.fromBase64 text ->
        let done = playGame net e r p s
        in W.reply (joinWith "," (map show (scores done)) <> ";" <> Net.toBase64 done.net)
  _ -> W.reply ""
