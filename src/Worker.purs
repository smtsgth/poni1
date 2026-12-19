-- | The practice worker: plays one self-play game per request, away from the page.
-- | A request is "players;explore;rate;seed;network", the reply "scores;network".
module Worker (main) where

import Prelude

import Data.Int (fromString)
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Effect (Effect)
import FFI.Worker as W
import Jelly.Net as Net
import Jelly.Train (playGame, scores)

main :: Effect Unit
main = W.onRequest \msg -> case split (Pattern ";") msg of
  [ players, explore, rate, seed, text ]
    | Just p <- fromString players
    , Just e <- Number.fromString explore
    , Just r <- Number.fromString rate
    , Just s <- fromString seed
    , Just net <- Net.fromBase64 text ->
        let done = playGame net e r p s
        in W.reply (joinWith "," (map show (scores done)) <> ";" <> Net.toBase64 done.net)
  _ -> W.reply ""
