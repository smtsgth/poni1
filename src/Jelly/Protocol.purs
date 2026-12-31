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

import Data.Array (length, mapMaybe, uncons)
import Data.Int (fromString, round, toNumber)
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Data.Traversable (traverse)
import FFI.Worker (pack, unpack)
import Jelly.Config (Traits)
import Jelly.Core (Pair, Piece, coloursOf, pairsOf, spawnY)
import Jelly.Net (Net)
import Jelly.Net as Net
import Jelly.Train (Rival(..), ValueSample)

-- | The script a worker runs (built from `Worker`).
workerScript :: String
workerScript = "js/worker.js"

-- | What the page asks of a worker. A worker sees none of the page's state, so a request holds all
-- | that the answer depends on, the network included.
data Request
  -- | Where should a neural CPU put its pair, looking ahead? `idx` and `qi` (the board and its
  -- | pair counter) come back with the answer.
  = Place
      { idx :: Int, qi :: Int, think :: Int, minChain :: Int, explore :: Number, seed :: Int
      , cur :: Piece, nx :: Pair, grid :: Array Int, net :: Net
      }
  -- | Where should a hand-made CPU that reads far put its pair?
  | Read
      { idx :: Int, qi :: Int, minChain :: Int, seed :: Int
      , cur :: Piece, nx :: Pair, coming :: Array Pair, grid :: Array Int, traits :: Traits
      }
  -- | Where should the pair go, knowing the pairs to come?
  | Search { idx :: Int, qi :: Int, minChain :: Int, cur :: Piece, later :: Array Pair, grid :: Array Int }
  -- | Play a practice game and learn from it.
  | Play { rivals :: Array Rival, explore :: Number, rate :: Number, seed :: Int, net :: Net }
  -- | Collect the teacher's worths of boards in a game of `ms`.
  | Collect { seed :: Int, ms :: Number, net :: Net }
  -- | How does the network do in a few fixed games?
  | Try Net

-- | A request as a message: "P" to place a pair, "C" for a CPU that reads far, a number first
-- | for a practice game, "I" for lessons from the teacher, "E" for a trial.
writeRequest :: Request -> String
writeRequest = case _ of
  Place q -> fields
    [ "P", show q.idx, show q.qi, show q.think, show q.minChain, show q.explore, show q.seed, show q.cur.x, show q.cur.r
    , show q.cur.a, show q.cur.b, show q.nx.a, show q.nx.b, list q.grid, Net.toBase64 q.net
    ]
  Read q -> fields
    [ "C", show q.idx, show q.qi, show q.minChain, show q.seed, show q.cur.x, show q.cur.r, show q.cur.a, show q.cur.b
    , list (coloursOf ([ q.nx ] <> q.coming)), list q.grid, list (traitNumbers q.traits)
    ]
  Search q -> fields
    [ "D", show q.idx, show q.qi, show q.minChain, show q.cur.x, show q.cur.r, show q.cur.a, show q.cur.b
    , list (coloursOf q.later), list q.grid
    ]
  Play q -> fields [ joinWith "~" (map writeRival q.rivals), show q.explore, show q.rate, show q.seed, Net.toBase64 q.net ]
  Collect q -> fields [ "I", show q.seed, show q.ms, Net.toBase64 q.net ]
  Try net -> fields [ "E", Net.toBase64 net ]

-- | Read a request; nothing if any part of it is not as it should be.
readRequest :: String -> Maybe Request
readRequest msg = case fieldsOf msg of
  [ "P", i, q, t, m, e, s, cx, cr, ca, cb, na, nb, g, text ] -> do
    -- (in each of these, one part that cannot be read makes the whole nothing)
    idx <- fromString i
    qi <- fromString q
    think <- fromString t
    minChain <- fromString m
    explore <- Number.fromString e
    seed <- fromString s
    cur <- pieceOf cx cr ca cb
    nx <- pairOf na nb
    grid <- wholes g
    net <- Net.fromBase64 text
    pure (Place { idx, qi, think, minChain, explore, seed, cur, nx, grid, net })
  -- (the fields come in the order in which `writeRequest` puts them)
  [ "C", i, q, m, s, cx, cr, ca, cb, ps, g, tr ] -> do
    idx <- fromString i
    qi <- fromString q
    minChain <- fromString m
    seed <- fromString s
    cur <- pieceOf cx cr ca cb
    colours <- wholes ps
    grid <- wholes g
    traits <- traverse Number.fromString (itemsOf tr) >>= traitsFrom
    -- the pairs come as one list, the next one first
    { head: nx, tail: coming } <- uncons (pairsOf colours)
    pure (Read { idx, qi, minChain, seed, cur, nx, coming, grid, traits })
  [ "D", i, q, m, cx, cr, ca, cb, ps, g ] -> do
    idx <- fromString i
    qi <- fromString q
    minChain <- fromString m
    cur <- pieceOf cx cr ca cb
    colours <- wholes ps
    grid <- wholes g
    pure (Search { idx, qi, minChain, cur, later: pairsOf colours, grid })
  [ "I", s, t, text ] -> do
    seed <- fromString s
    ms <- Number.fromString t
    net <- Net.fromBase64 text
    pure (Collect { seed, ms, net })
  [ "E", text ] -> Try <$> Net.fromBase64 text
  -- no letter first: a practice game
  [ p, e, l, s, text ] -> do
    rivals <- traverse readRival (split (Pattern "~") p)
    explore <- Number.fromString e
    rate <- Number.fromString l
    seed <- fromString s
    net <- Net.fromBase64 text
    pure (Play { rivals, explore, rate, seed, net })
  _ -> Nothing

-- | A rival of practice: "s" the learner itself, "h:…" a CPU as it is set, "n:…" fixed weights.
writeRival :: Rival -> String
writeRival = case _ of
  Itself -> "s"
  Hand h -> joinWith ":" [ "h", show h.lv, show h.style, list (traitNumbers h.traits) ]
  Weighted w -> joinWith ":" [ "n", show w.id, if w.learns then "1" else "0", Net.toBase64 w.net ]

-- | Read it back.
readRival :: String -> Maybe Rival
readRival text = case split (Pattern ":") text of
  [ "s" ] -> Just Itself
  [ "h", l, s, tr ] -> do
    lv <- fromString l
    style <- fromString s
    traits <- traverse Number.fromString (itemsOf tr) >>= traitsFrom
    pure (Hand { lv, traits, style })
  [ "n", i, l, text' ] -> do
    id <- fromString i
    net <- Net.fromBase64 text'
    pure (Weighted { id, net, learns: l == "1" })
  _ -> Nothing

-- | A list of whole numbers.
wholes :: String -> Maybe (Array Int)
wholes = traverse fromString <<< itemsOf

-- | Two colours as a pair.
pairOf :: String -> String -> Maybe Pair
pairOf a b = { a: _, b: _ } <$> fromString a <*> fromString b

-- | The pair in hand, which has just come in: its column, turn and colours.
pieceOf :: String -> String -> String -> String -> Maybe Piece
pieceOf x r a b = { x: _, y: spawnY, r: _, a: _, b: _ } <$> fromString x <*> fromString r <*> fromString a <*> fromString b

-- | How a CPU plays, as a list of numbers in a fixed order.
traitNumbers :: Traits -> Array Number
traitNumbers t =
  [ t.delay, t.stepMs, toNumber t.drop, t.noise, toNumber t.depth, t.nextChain, t.nextLinks, t.nextLow
  , toNumber t.aim, t.links, t.low, toNumber t.danger, toNumber t.tactics
  ]

-- | Read that list back; the order must be the same as in `traitNumbers`.
traitsFrom :: Array Number -> Maybe Traits
traitsFrom = case _ of
  [ delay, stepMs, drop, noise, depth, nextChain, nextLinks, nextLow, aim, links, low, danger, tactics ] ->
    Just
      { delay, stepMs, drop: round drop, noise, depth: round depth, nextChain, nextLinks, nextLow
      , aim: round aim, links, low, danger: round danger, tactics: round tactics
      }
  _ -> Nothing

-- ---- the answers, one for each request ----

-- | The placement chosen, and what the board it leads to looks like (for learning).
type Placed = { idx :: Int, qi :: Int, x :: Int, r :: Int, feat :: Array Number }

-- | The answer to `Place` and to `Read`.
writePlaced :: Placed -> String
writePlaced p = fields [ "P", show p.idx, show p.qi, show p.x, show p.r, list p.feat ]

-- | Read it back.
readPlaced :: String -> Maybe Placed
readPlaced msg = case fieldsOf msg of
  [ "P", i, q, cx, cr, f ] -> do
    idx <- fromString i
    qi <- fromString q
    x <- fromString cx
    r <- fromString cr
    pure { idx, qi, x, r, feat: mapMaybe Number.fromString (itemsOf f) }
  _ -> Nothing

-- | The CPUs' scores in the practice game, the network after it, and the rivals' weights that
-- | learned too.
type Played = { scores :: Array Int, net :: Net, others :: Array { id :: Int, net :: Net } }

-- | The answer to `Play`.
writePlayed :: Played -> String
writePlayed p = fields ([ list p.scores, Net.toBase64 p.net ] <> map other p.others)
  where
  other o = show o.id <> ":" <> Net.toBase64 o.net

-- | Read it back.
readPlayed :: String -> Maybe Played
readPlayed msg = case uncons (fieldsOf msg) of
  Just { head: scores, tail } | Just { head: text, tail: rest } <- uncons tail -> do
    net <- Net.fromBase64 text
    others <- traverse other rest
    pure { scores: mapMaybe fromString (itemsOf scores), net, others }
  _ -> Nothing
  where
  other field = case split (Pattern ":") field of
    [ i, text ] -> { id: _, net: _ } <$> fromString i <*> Net.fromBase64 text
    _ -> Nothing

-- | How many boards were judged, and the boards.
writeLessons :: Array ValueSample -> String
writeLessons xs = fields [ show (length xs), pack xs ]

-- | Read them back.
readLessons :: String -> Maybe (Array ValueSample)
readLessons msg = case fieldsOf msg of
  [ _, text ] -> Just (unpack text)
  _ -> Nothing

-- | The longest chain and the score, averaged over the fixed games.
type Tried = { chain :: Number, score :: Number }

-- | The answer to `Try`.
writeTried :: Tried -> String
writeTried t = fields [ show t.chain, show t.score ]

-- | Read it back.
readTried :: String -> Maybe Tried
readTried msg = case fieldsOf msg of
  [ c, s ] -> { chain: _, score: _ } <$> Number.fromString c <*> Number.fromString s
  _ -> Nothing

-- ---- fields and lists ----

-- | The parts of a message as one string.
fields :: Array String -> String
fields = joinWith ";"

-- | A message taken apart again.
fieldsOf :: String -> Array String
fieldsOf = split (Pattern ";")

-- | A list inside a field.
list :: forall a. Show a => Array a -> String
list = joinWith "," <<< map show

-- | Such a list taken apart again.
itemsOf :: String -> Array String
itemsOf = split (Pattern ",")
