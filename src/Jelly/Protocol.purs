-- | How the page and its workers talk: every message is one string, and only this module
-- | writes and reads them. Fields are separated by ";", lists by ",", and a network travels as
-- | base64 text (`Net.toBase64`). A request starts with a letter that says what is asked (a
-- | practice game has none). A worker answers a request it cannot read with an empty string,
-- | so the page never waits for nothing.
module Jelly.Protocol
  ( workerScript
  , Request(..), writeRequest, readRequest
  , Placed, writePlaced, readPlaced
  , Played, writePlayed, readPlayed
  , writeLessons, readLessons
  , Tried, writeTried, readTried
  ) where

import Prelude

import Data.Array (length, mapMaybe)
import Data.Int (fromString)
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Data.Traversable (traverse)
import FFI.Worker (pack, unpack)
import Jelly.Core (Pair, Piece, spawnY)
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Train (ValueSample)

-- | The script a worker runs (built from `Worker`).
workerScript :: String
workerScript = "js/worker.js"

data Request
  -- | Where should a neural CPU put its pair, looking ahead? `idx` and `qi` (the board and its
  -- | pair counter) come back with the answer.
  = Place { idx :: Int, qi :: Int, think :: Int, minChain :: Int, explore :: Number, seed :: Int, cur :: Piece, nx :: Pair, grid :: Array Int, net :: Net }
  -- | Play a practice game and learn from it.
  | Play { players :: Int, explore :: Number, rate :: Number, seed :: Int, net :: Net }
  -- | Collect the teacher's worths of boards in a game of `ms`.
  | Collect { seed :: Int, ms :: Number, net :: Net }
  -- | How does the network do in a few fixed games?
  | Try Net

writeRequest :: Request -> String
writeRequest = case _ of
  Place q -> fields
    [ "P", show q.idx, show q.qi, show q.think, show q.minChain, show q.explore, show q.seed, show q.cur.x, show q.cur.r
    , show q.cur.a, show q.cur.b, show q.nx.a, show q.nx.b, list q.grid, Net.toBase64 q.net
    ]
  Play q -> fields [ show q.players, show q.explore, show q.rate, show q.seed, Net.toBase64 q.net ]
  Collect q -> fields [ "I", show q.seed, show q.ms, Net.toBase64 q.net ]
  Try net -> fields [ "E", Net.toBase64 net ]

readRequest :: String -> Maybe Request
readRequest msg = case fieldsOf msg of
  [ "P", i, q, t, m, e, s, cx, cr, ca, cb, na, nb, g, text ] -> do
    idx <- fromString i
    qi <- fromString q
    think <- fromString t
    minChain <- fromString m
    explore <- Number.fromString e
    seed <- fromString s
    x <- fromString cx
    r <- fromString cr
    a <- fromString ca
    b <- fromString cb
    nextA <- fromString na
    nextB <- fromString nb
    grid <- traverse fromString (itemsOf g)
    net <- Net.fromBase64 text
    pure (Place { idx, qi, think, minChain, explore, seed, cur: { x, y: spawnY, r, a, b }, nx: { a: nextA, b: nextB }, grid, net })
  [ "I", s, t, text ] -> do
    seed <- fromString s
    ms <- Number.fromString t
    net <- Net.fromBase64 text
    pure (Collect { seed, ms, net })
  [ "E", text ] -> Try <$> Net.fromBase64 text
  [ p, e, l, s, text ] -> do
    players <- fromString p
    explore <- Number.fromString e
    rate <- Number.fromString l
    seed <- fromString s
    net <- Net.fromBase64 text
    pure (Play { players, explore, rate, seed, net })
  _ -> Nothing

-- ---- the answers, one for each request ----

-- | The placement chosen, and what the board it leads to looks like (for learning).
type Placed = { idx :: Int, qi :: Int, x :: Int, r :: Int, feat :: Array Number }

writePlaced :: Placed -> String
writePlaced p = fields [ "P", show p.idx, show p.qi, show p.x, show p.r, list p.feat ]

readPlaced :: String -> Maybe Placed
readPlaced msg = case fieldsOf msg of
  [ "P", i, q, cx, cr, f ] -> do
    idx <- fromString i
    qi <- fromString q
    x <- fromString cx
    r <- fromString cr
    pure { idx, qi, x, r, feat: mapMaybe Number.fromString (itemsOf f) }
  _ -> Nothing

-- | The CPUs' scores in the practice game, and the network after it.
type Played = { scores :: Array Int, net :: Net }

writePlayed :: Played -> String
writePlayed p = fields [ list p.scores, Net.toBase64 p.net ]

readPlayed :: String -> Maybe Played
readPlayed msg = case fieldsOf msg of
  [ scores, text ] -> { scores: mapMaybe fromString (itemsOf scores), net: _ } <$> Net.fromBase64 text
  _ -> Nothing

-- | How many boards were judged, and the boards.
writeLessons :: Array ValueSample -> String
writeLessons xs = fields [ show (length xs), pack xs ]

readLessons :: String -> Maybe (Array ValueSample)
readLessons msg = case fieldsOf msg of
  [ _, text ] -> Just (unpack text)
  _ -> Nothing

-- | The longest chain and the score, averaged over the fixed games.
type Tried = { chain :: Number, score :: Number }

writeTried :: Tried -> String
writeTried t = fields [ show t.chain, show t.score ]

readTried :: String -> Maybe Tried
readTried msg = case fieldsOf msg of
  [ c, s ] -> { chain: _, score: _ } <$> Number.fromString c <*> Number.fromString s
  _ -> Nothing

-- ---- fields and lists ----

fields :: Array String -> String
fields = joinWith ";"

fieldsOf :: String -> Array String
fieldsOf = split (Pattern ";")

list :: forall a. Show a => Array a -> String
list = joinWith "," <<< map show

itemsOf :: String -> Array String
itemsOf = split (Pattern ",")
