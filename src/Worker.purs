-- | Everything crosses the worker boundary as one string; fields are separated by ";" and
-- | lists by ",", and the network travels as base64 text (`Net.toBase64`). A request that
-- | does not match any form below gets an empty reply, so the page never waits for nothing.
-- |
-- | The practice worker: plays one self-play game per request, away from the page.
-- | A request is "players;explore;rate;seed;network", the reply "scores;network".
-- | A request "P;board;counter;think;minChain;explore;seed;x;rotation;a;b;next a;next b;grid;network" asks for a
-- | neural CPU's placement with looking ahead; the reply is "P;board;counter;x;rotation;features".
-- | A request "I;seed;ms;network" lets teachers play and teaches the network from them; the reply is "decisions;text of the decisions".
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
import FFI.Samples as Samples
import Data.Traversable (traverse)
import Jelly.AI.Neural (planOn)
import Jelly.Imitate (collectValues)
import Jelly.Train (playGame, scores)

-- | How many fixed games a trial plays.
-- | A trial uses these fixed seeds (900031, 900062, ...), so networks are compared on the
-- | same games.
trialGames :: Int
trialGames = 20

main :: Effect Unit
main = W.onRequest \msg -> case split (Pattern ";") msg of
  [ "P", idx, qi, think, rule, explore, seed, cx, cr, ca, cb, na, nb, grid, text ]
    | Just ns <- traverse fromString [ think, rule, seed, cx, cr, ca, cb, na, nb ]
    , [ th, minChain, sd, x, r, a, b, na', nb' ] <- ns
    , Just ex <- Number.fromString explore
    , Just g <- traverse fromString (split (Pattern ",") grid)
    , Just net <- Net.fromBase64 text ->
        let p = planOn minChain { net, explore: ex, deep: true, think: th } g { x, y: 1, r, a, b } { a: na', b: nb' } sd
        in W.reply (joinWith ";" [ "P", idx, qi, show p.x, show p.r, joinWith "," (map show p.feat) ])
  [ "I", seed, ms, text ]
    | Just s <- fromString seed
    , Just t <- Number.fromString ms
    , Just net <- Net.fromBase64 text ->
        -- the teacher's own games on even seeds, the network's games (judged by the teacher) on odd ones
        let
          samples = collectValues (s `mod` 2 == 1) net s t
        in W.reply (show (length samples) <> ";" <> Samples.encode samples)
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
