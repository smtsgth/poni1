-- | What is kept of the games people have played: the best of them by several measures, the
-- | totals, and a replay of every game that is among the best.
-- |
-- | A replay holds, for each board, where and when each pair was set down, and the grid
-- | after garbage fell; the rules work out the rest again when it is played
-- | (`Jelly.Replay`). All of it is plain text in the browser's storage.
module Jelly.Records
  ( Move, Patch, BoardLog, Replay, Entry, Totals, Records
  , Category, categories, ranking
  , emptyTotals, load, add, hasReplay, loadReplay
  ) where

import Prelude

import Data.Array as Array
import Data.Array (concatMap, drop, elem, filter, foldl, length, mapMaybe, mapWithIndex, nub, sort, sortBy, take, uncons, zipWith, (!!), (..))
import Data.Foldable (for_)
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split)
import Data.String as String
import Effect (Effect)
import Jelly.Config (chainCounts, rankingSize, replayBudget)
import Jelly.Dom (storeGet, storeRemove, storeSet)
import Jelly.Text as T

-- | A pair set down `t` ms into the game, its pivot at `x`, `y` turned `r`; the board had
-- | `score` then.
type Move = { t :: Int, x :: Int, y :: Int, r :: Int, score :: Int }

-- | The grid as it was when move `k` began, after garbage had fallen on it: a letter for
-- | each cell, "." for none, else its colour.
type Patch = { k :: Int, cells :: String }

-- | One board of a replayed game; `end` is when it was lost (-1: it was not) and `score`
-- | what it had at the finish. A patch with `k` = -1 is the grid at the finish.
type BoardLog = { name :: String, end :: Int, score :: Int, moves :: Array Move, patches :: Array Patch }

-- | `pairs` holds each board's queue of pairs, two colour numbers each (`Jelly.Replay`);
-- | the game took `length` ms.
type Replay = { id :: Int, length :: Int, minChain :: Int, pop :: Int, drop :: Int, pairs :: String, boards :: Array BoardLog }

-- | How a person's board did in one game. `result` is 1 for a win, -1 for a loss and 0 for
-- | a draw or a game alone.
type Entry =
  { replay :: Int, board :: Int, date :: String, players :: Int, result :: Int
  , score :: Int, chain :: Int, sent :: Int, big :: Int, groups :: Int, popped :: Int, clears :: Int, secs :: Int
  }

-- | Added up over every game. `chains` counts the chains by their length, from 1 (the last
-- | place for that length and longer).
type Totals = { games :: Int, wins :: Int, losses :: Int, popped :: Int, sent :: Int, clears :: Int, secs :: Int, chains :: Array Int }

type Records = { totals :: Totals, entries :: Array Entry, next :: Int }

type Category = { name :: String, value :: Entry -> Int, say :: Int -> String }

categories :: Array Category
categories =
  [ { name: T.recordScore, value: _.score, say: T.pointsScored }
  , { name: T.recordChain, value: _.chain, say: T.chains }
  , { name: T.recordSent, value: _.sent, say: T.pieces }
  , { name: T.recordBig, value: _.big, say: T.pieces }
  , { name: T.recordGroups, value: _.groups, say: T.groupsAtOnce }
  , { name: T.recordPopped, value: _.popped, say: T.pieces }
  , { name: T.recordClears, value: _.clears, say: T.times }
  ]

-- | The best `rankingSize` games by one measure, best first (those with none of it left out).
ranking :: Category -> Array Entry -> Array Entry
ranking c = take rankingSize <<< sortBy (comparing (negate <<< c.value) <> comparing _.replay) <<< filter (\e -> c.value e > 0)

emptyTotals :: Totals
emptyTotals = { games: 0, wins: 0, losses: 0, popped: 0, sent: 0, clears: 0, secs: 0, chains: map (const 0) (1 .. chainCounts) }

-- ---- storage ----

recordsKey :: String
recordsKey = "jelly-records"

replayKey :: Int -> String
replayKey id = "jelly-replay-" <> show id

load :: Effect Records
load = read <$> storeGet recordsKey ""

-- | Keep a finished game: its people's results (their `replay` is filled in here), what they
-- | add to the totals, and the replay if any of them is among the best. Replays of games
-- | that have dropped off every list are thrown away.
add :: Array Entry -> Array Int -> Replay -> Effect Unit
add new chains replay = do
  old <- load
  let
    id = old.next
    entries = old.entries <> map (_ { replay = id }) new
    best = concatMap (\c -> ranking c entries) categories
    kept = filter (\e -> best `has` e) entries
    ids list = nub (map _.replay list)
    t = old.totals
    totals = foldl tally (t { games = t.games + 1, chains = zipWith (+) t.chains chains }) new
  -- make room first, so that the lists themselves are always stored
  for_ (ids old.entries) \i -> unless (i `elem` ids kept) $ storeRemove (replayKey i)
  storeSet recordsKey (write { totals, entries: kept, next: id + 1 })
  when (id `elem` ids kept) do
    let text = writeReplay (replay { id = id })
    trim (replayBudget - String.length text) (Array.reverse (sort (filter (_ /= id) (ids kept))))
    storeSet (replayKey id) text
  where
  -- the newest replays stay as long as they fit; older ones are thrown away
  trim room list = for_ (uncons list) \{ head: i, tail } -> do
    size <- String.length <$> storeGet (replayKey i) ""
    when (size > room) $ storeRemove (replayKey i)
    trim (if size > room then room else room - size) tail
  has list e = length (filter (\o -> o.replay == e.replay && o.board == e.board) list) > 0
  tally t e = t
    { wins = t.wins + (if e.result > 0 then 1 else 0), losses = t.losses + (if e.result < 0 then 1 else 0)
    , popped = t.popped + e.popped, sent = t.sent + e.sent, clears = t.clears + e.clears, secs = t.secs + e.secs
    }

-- | Whether a game's replay is still kept (the oldest go when there are too many).
hasReplay :: Int -> Effect Boolean
hasReplay id = (_ /= "") <$> storeGet (replayKey id) ""

loadReplay :: Int -> Effect (Maybe Replay)
loadReplay id = readReplay <$> storeGet (replayKey id) ""

-- ---- as text ----

lines :: String -> Array String
lines = split (Pattern "\n")

fields :: String -> Array String
fields = split (Pattern "|")

-- | The numbers of a comma-separated list (what is no number is left out).
numbers :: String -> Array Int
numbers = mapMaybe fromString <<< split (Pattern ",")

-- | A text that can stand as a field.
plain :: String -> String
plain = replaceAll (Pattern "|") (Replacement "/") <<< replaceAll (Pattern "\n") (Replacement " ")

commas :: Array Int -> String
commas = joinWith "," <<< map show

write :: Records -> String
write r = joinWith "\n" ([ head_, commas t.chains ] <> map entry r.entries)
  where
  t = r.totals
  head_ = commas [ r.next, t.games, t.wins, t.losses, t.popped, t.sent, t.clears, t.secs ]
  entry e = plain e.date <> "|" <> commas [ e.replay, e.board, e.players, e.result, e.score, e.chain, e.sent, e.big, e.groups, e.popped, e.clears, e.secs ]

read :: String -> Records
read s =
  let
    ls = lines s
    h = numbers (fromMaybe "" (ls !! 0))
    at i = fromMaybe 0 (h !! i)
    counted = numbers (fromMaybe "" (ls !! 1))
  in
    { next: max 1 (at 0)
    , totals:
        { games: at 1, wins: at 2, losses: at 3, popped: at 4, sent: at 5, clears: at 6, secs: at 7
        , chains: mapWithIndex (\i _ -> fromMaybe 0 (counted !! i)) emptyTotals.chains
        }
    , entries: mapMaybe entry (drop 2 ls)
    }
  where
  entry line = case fields line of
    [ date, rest ] -> case numbers rest of
      [ replay, board, players, result, score, chain, sent, big, groups, popped, clears, secs ] ->
        Just { date, replay, board, players, result, score, chain, sent, big, groups, popped, clears, secs }
      _ -> Nothing
    _ -> Nothing

writeReplay :: Replay -> String
writeReplay r = joinWith "\n" ([ commas [ r.id, r.minChain, r.pop, r.drop, r.length ], r.pairs ] <> map board r.boards)
  where
  board b = joinWith "|"
    [ plain b.name, show b.end, show b.score
    , joinWith ";" (map (\m -> commas [ m.t, m.x, m.y, m.r, m.score ]) b.moves)
    , joinWith ";" (map (\p -> show p.k <> "," <> p.cells) b.patches)
    ]

readReplay :: String -> Maybe Replay
readReplay s = case uncons (lines s) of
  Just { head: h, tail } -> case numbers h, uncons tail of
    [ id, minChain, pop, dropMs, ms ], Just { head: pairs, tail: rest } ->
      Just { id, minChain, pop, drop: dropMs, length: ms, pairs, boards: mapMaybe board rest }
    _, _ -> Nothing
  Nothing -> Nothing
  where
  board line = case fields line of
    [ name, end, score, moves, patches ] -> { e: _, s: _ } <$> fromString end <*> fromString score <#> \n ->
      { name, end: n.e, score: n.s, moves: mapMaybe move (split (Pattern ";") moves), patches: mapMaybe patch (split (Pattern ";") patches) }
    _ -> Nothing
  move m = case numbers m of
    [ t, x, y, r, score ] -> Just { t, x, y, r, score }
    _ -> Nothing
  patch p = case split (Pattern ",") p of
    [ k, cells ] -> fromString k <#> \n -> { k: n, cells }
    _ -> Nothing
