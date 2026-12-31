-- | What is kept of the games played, for people and for CPUs apart: the best of them by several
-- | measures, the totals, and a replay of every game that is among the best.
-- |
-- | A replay holds, for each board, where and when each pair was set down, and the grid
-- | after garbage fell; the rules work out the rest again when it is played
-- | (`Jelly.Replay`). All of it is plain text in the browser's storage.
module Jelly.Records
  ( Move, Patch, BoardLog, Replay, Entry, Totals, Records
  , Who(..), Played, Category, categories, ranking
  , emptyTotals, load, add, hasReplay, loadReplay
  , shown, merge, export, saveOthers, clear, clearedAt, clearedKey, stamp
  ) where

import Prelude

import Data.Array as Array
import Data.Array (any, concatMap, drop, elem, filter, find, foldl, head, mapMaybe, mapWithIndex, nub, null, sort, sortBy, take, uncons, zipWith, (!!), (..))
import Data.Foldable (foldM, for_)
import Data.Map as M
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Number as Number
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split)
import Data.String as String
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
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

-- | How a board did in one game. `name` is what a CPU was called ("" for a person). `result`
-- | is 1 for a win, -1 for a loss and 0 for a draw or a game alone.
type Entry =
  { replay :: Int, board :: Int, name :: String, date :: String, players :: Int, result :: Int
  , score :: Int, chain :: Int, sent :: Int, big :: Int, groups :: Int, popped :: Int, clears :: Int, secs :: Int
  }

-- | Added up over every game. `chains` counts the chains by their length, from 1 (the last
-- | place for that length and longer).
type Totals = { games :: Int, wins :: Int, losses :: Int, popped :: Int, sent :: Int, clears :: Int, secs :: Int, chains :: Array Int }

-- | All that is kept of one kind of player: the totals, the results that are among the best, and
-- | the number the next game gets.
type Records = { totals :: Totals, entries :: Array Entry, next :: Int }

-- | Whose records.
data Who = People | Cpus

derive instance eqWho :: Eq Who

-- | One of the measures games are ranked by: its name, where it is in an entry and how it is
-- | written.
type Category = { name :: String, value :: Entry -> Int, say :: Int -> String }

-- | The measures, in the order of their buttons.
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

-- | Before the first game.
emptyTotals :: Totals
emptyTotals = { games: 0, wins: 0, losses: 0, popped: 0, sent: 0, clears: 0, secs: 0, chains: map (const 0) (1 .. chainCounts) }

-- ---- storage ----

-- | Where the records of people, and of CPUs, are stored.
recordsKey :: Who -> String
recordsKey = case _ of
  People -> "records"
  Cpus -> "records-cpu"

-- | Where the replay of a game is stored, by the game's number.
replayKey :: Int -> String
replayKey id = "replay-" <> show id

-- | Read the records of people or of CPUs (empty ones if there are none).
load :: Who -> Effect Records
load who = read <$> storeGet (recordsKey who) ""

-- | What the boards of one kind did in a finished game: their results (`replay` is filled in
-- | by `add`), and their chains counted by length.
type Played = { entries :: Array Entry, chains :: Array Int }

-- | Keep a finished game: the results of its people and its CPUs, what they add to the totals,
-- | and the replay if any of them is among the best. Replays of games that have dropped off
-- | every list are thrown away.
add :: { people :: Played, cpus :: Played } -> Replay -> Effect Unit
add new replay = do
  oldPeople <- load People
  oldCpus <- load Cpus
  let
    id = max oldPeople.next oldCpus.next
    people = include id new.people oldPeople
    cpus = include id new.cpus oldCpus
  keep { people: oldPeople, cpus: oldCpus } { people, cpus }
    (if null new.people.entries && null new.cpus.entries then M.empty else M.singleton id (writeReplay (replay { id = id })))

-- | The records of both kinds.
type Both = { people :: Records, cpus :: Records }

-- | Store both lists and the replays `new` (by game number) in place of `old`: as many replays
-- | as there is room for, and none for a game that has dropped off every list.
keep :: Both -> Both -> M.Map Int String -> Effect Unit
keep old both new = do
  let
    -- in the order they stay in while there is room: people's games, then those of CPUs alone,
    -- the newest first
    kept = nub (newest both.people <> newest both.cpus)
  -- make room first, so that the lists themselves are always stored
  for_ (newest old.people <> newest old.cpus) \i -> unless (i `elem` kept) $ storeRemove (replayKey i)
  fitting <- fit replayBudget kept
  unless (null both.people.entries) $ storeSet (recordsKey People) (write both.people)
  unless (null both.cpus.entries) $ storeSet (recordsKey Cpus) (write both.cpus)
  for_ fitting \i -> for_ (M.lookup i new) (storeSet (replayKey i))
  where
  newest r = Array.reverse (sort (nub (map _.replay r.entries)))
  -- the replays that no longer fit are thrown away; gives the games whose replay does
  fit room list = case uncons list of
    Nothing -> pure []
    Just { head: i, tail } -> do
      n <- String.length <$> maybe (storeGet (replayKey i) "") pure (M.lookup i new)
      if n <= room then Array.cons i <$> fit (room - n) tail
      else storeRemove (replayKey i) *> fit room tail

-- | The records with one more game, number `id`, in them: only what is among the best stays
-- | in the list. (A game that had no such board changes nothing.)
include :: Int -> Played -> Records -> Records
include id new old
  | null new.entries = old
  | otherwise = { totals: foldl tally played new.entries, entries: onlyBest entries, next: id + 1 }
  where
  -- the totals count every game; the entries only stay if some list still shows them
  t = old.totals
  played = t { games = t.games + 1, chains = zipWith (+) t.chains new.chains }
  entries = old.entries <> map (_ { replay = id }) new.entries
  -- the totals with one board's entry added
  tally sum e = sum
    { wins = sum.wins + (if e.result > 0 then 1 else 0), losses = sum.losses + (if e.result < 0 then 1 else 0)
    , popped = sum.popped + e.popped, sent = sum.sent + e.sent, clears = sum.clears + e.clears, secs = sum.secs + e.secs
    }

-- | The entries that some list still shows.
onlyBest :: Array Entry -> Array Entry
onlyBest entries = filter (\e -> any (\o -> o.replay == e.replay && o.board == e.board) best) entries
  where
  best = concatMap (\c -> ranking c entries) categories

-- ---- shared between devices ----
-- What is shared is a set of named texts, much like the storage itself: the two lists under
-- their keys, the replays under theirs, and each device's totals under a key with its name, so
-- that no game is counted twice.

-- | The records with the totals of the other devices added: what is shown.
shown :: Who -> Effect Records
shown who = do
  mine <- load who
  others <- read <$> storeGet (othersKey who) ""
  pure mine { totals = plus mine.totals others.totals }

-- | Where the sum of the other devices' totals is stored.
othersKey :: Who -> String
othersKey who = "others-" <> recordsKey who

-- | What the shared name of a device's totals begins with.
totalsPrefix :: Who -> String
totalsPrefix who = "totals:" <> recordsKey who <> ":"

-- | Two totals added up.
plus :: Totals -> Totals -> Totals
plus a b =
  { games: a.games + b.games, wins: a.wins + b.wins, losses: a.losses + b.losses, popped: a.popped + b.popped
  , sent: a.sent + b.sent, clears: a.clears + b.clears, secs: a.secs + b.secs, chains: zipWith (+) a.chains b.chains
  }

-- | Store what the devices other than `device` have added up.
saveOthers :: String -> M.Map String String -> Effect Unit
saveOthers device there = for_ [ People, Cpus ] \who -> do
  let
    theirs = M.filterKeys (\k -> String.indexOf (Pattern (totalsPrefix who)) k == Just 0 && k /= totalsPrefix who <> device) there
    sum' = foldl (\t text -> plus t (read text).totals) emptyTotals (Array.fromFoldable (M.values theirs))
  storeSet (othersKey who) (write { totals: sum', entries: [], next: 1 })

-- | Take the games of the shared records into the ones here; gives how many were new. A game
-- | that is here already is told by a board with the same results, whatever its number.
merge :: M.Map String String -> Effect Int
merge there = do
  people <- load People
  cpus <- load Cpus
  let
    old = { people, cpus }
    theirs = { people: read (text (recordsKey People)), cpus: read (text (recordsKey Cpus)) }
    games = nub (map _.replay (theirs.people.entries <> theirs.cpus.entries))
    all = foldl (take1 old theirs) { people, cpus, new: [], added: 0 } games
    next = max all.people.next all.cpus.next
    both =
      { people: all.people { entries = onlyBest all.people.entries, next = next }
      , cpus: all.cpus { entries = onlyBest all.cpus.entries, next = next }
      }
  -- the replays that are not here yet
  new <- foldM
    ( \m g -> do
        mine <- storeGet (replayKey g.to) ""
        pure case readReplay (text (replayKey g.from)) of
          Just r | mine == "" -> M.insert g.to (writeReplay (r { id = g.to })) m
          _ -> m
    )
    M.empty
    all.new
  keep old both new
  pure all.added
  where
  text k = fromMaybe "" (M.lookup k there)
  take1 old theirs acc from =
    let
      of' r = filter (\e -> e.replay == from) r.entries
      same mine e = map _.replay (find (\m -> m { replay = 0 } == e { replay = 0 }) mine)
      found = head (mapMaybe (same old.people.entries) (of' theirs.people) <> mapMaybe (same old.cpus.entries) (of' theirs.cpus))
      to = fromMaybe (max acc.people.next acc.cpus.next) found
      into r es = r
        { next = max r.next (to + 1)
        , entries = r.entries <> filter (\e -> not (any (\m -> m.replay == to && m.board == e.board) r.entries)) (map (_ { replay = to }) es)
        }
    in
      { people: into acc.people (of' theirs.people), cpus: into acc.cpus (of' theirs.cpus)
      , new: Array.snoc acc.new { from, to }, added: acc.added + (if isNothing found then 1 else 0)
      }

-- | What to share from here, `there` being what is shared so far (the other devices' totals
-- | stay as they are).
export :: String -> M.Map String String -> Effect (M.Map String String)
export device there = do
  people <- load People
  cpus <- load Cpus
  replays <- for (nub (map _.replay (people.entries <> cpus.entries))) \i ->
    Tuple (replayKey i) <$> storeGet (replayKey i) ""
  let
    totals = M.filterKeys (\k -> String.indexOf (Pattern "totals:") k == Just 0) there
    mine who r = Tuple (totalsPrefix who <> device) (write { totals: r.totals, entries: [], next: 1 })
  pure $ M.union
    ( M.fromFoldable
        ( [ Tuple (recordsKey People) (write people), Tuple (recordsKey Cpus) (write cpus), mine People people, mine Cpus cpus ]
            <> filter (\(Tuple _ t) -> t /= "") replays
        )
    )
    totals

-- | When the records were last cleared (ms since 1970), here or on a device that told of it;
-- | 0 if never.
clearedAt :: Effect Number
clearedAt = fromMaybe 0.0 <<< Number.fromString <$> storeGet clearedKey ""

-- | Forget all games, as of the time `at`.
clear :: Number -> Effect Unit
clear at = do
  for_ [ People, Cpus ] \who -> do
    records <- load who
    for_ records.entries (storeRemove <<< replayKey <<< _.replay)
    storeRemove (recordsKey who)
    storeRemove (othersKey who)
  storeSet clearedKey (show at)

-- | Where that time is stored.
clearedKey :: String
clearedKey = "records-cleared"

-- | The stored lists as one text, which differs after a game or a clearing: whether there is
-- | anything new to share.
stamp :: Effect String
stamp = joinWith "\n" <$> traverse (\k -> storeGet k "") [ recordsKey People, recordsKey Cpus, clearedKey ]

-- | Whether a game's replay is still kept (the oldest go when there are too many).
hasReplay :: Int -> Effect Boolean
hasReplay id = (_ /= "") <$> storeGet (replayKey id) ""

-- | Read the replay of a game, if it is still kept.
loadReplay :: Int -> Effect (Maybe Replay)
loadReplay id = readReplay <$> storeGet (replayKey id) ""

-- ---- as text ----

-- | A text by its lines.
lines :: String -> Array String
lines = split (Pattern "\n")

-- | A line by its fields.
fields :: String -> Array String
fields = split (Pattern "|")

-- | The numbers of a comma-separated list (what is no number is left out).
numbers :: String -> Array Int
numbers = mapMaybe fromString <<< split (Pattern ",")

-- | A text that can stand as a field.
plain :: String -> String
plain = replaceAll (Pattern "|") (Replacement "/") <<< replaceAll (Pattern "\n") (Replacement " ")

-- | Numbers as a comma-separated list, as `numbers` reads it.
commas :: Array Int -> String
commas = joinWith "," <<< map show

-- | Records as text. The first line has the next number and the totals, the second the chains by
-- | length, and each further line one entry: its date, its numbers and, for a CPU, its name.
write :: Records -> String
write r = joinWith "\n" ([ head_, commas t.chains ] <> map entry r.entries)
  where
  t = r.totals
  -- (the order here is the one `read` expects)
  head_ = commas [ r.next, t.games, t.wins, t.losses, t.popped, t.sent, t.clears, t.secs ]
  entry e = joinWith "|" ([ plain e.date, commas (marks e) ] <> (if e.name == "" then [] else [ plain e.name ]))
  -- an entry's numbers, in the order in which `resultOf` reads them
  marks e = [ e.replay, e.board, e.players, e.result, e.score, e.chain, e.sent, e.big, e.groups, e.popped, e.clears, e.secs ]

-- | Read them back. What is missing counts as 0, and an entry that cannot be read is left out,
-- | so that records of an earlier version do no harm.
read :: String -> Records
read s =
  let
    ls = lines s
    h = numbers (fromMaybe "" (ls !! 0))
    -- (what is missing at the end, from an earlier version, is 0)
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
  -- people's entries have no name
  entry line = case fields line of
    [ date, rest ] -> resultOf date "" rest
    [ date, rest, name ] -> resultOf date name rest
    _ -> Nothing
  resultOf date name rest = case numbers rest of
    [ replay, board, players, result, score, chain, sent, big, groups, popped, clears, secs ] ->
      Just { date, name, replay, board, players, result, score, chain, sent, big, groups, popped, clears, secs }
    _ -> Nothing

-- | A replay as text: a line with its number, rules and length, one with the queues of pairs,
-- | then a line for each board with its name, end, score, moves and patches.
writeReplay :: Replay -> String
writeReplay r = joinWith "\n" ([ commas [ r.id, r.minChain, r.pop, r.drop, r.length ], r.pairs ] <> map board r.boards)
  where
  board b = joinWith "|"
    -- a move is its time, column, row, turn and score; a patch how many moves had been
    -- made by then and the cells as they really were
    [ plain b.name, show b.end, show b.score
    , joinWith ";" (map (\m -> commas [ m.t, m.x, m.y, m.r, m.score ]) b.moves)
    , joinWith ";" (map (\p -> show p.k <> "," <> p.cells) b.patches)
    ]

-- | Read it back; nothing if the first lines are not as they should be.
readReplay :: String -> Maybe Replay
readReplay s = case uncons (lines s) of
  Just { head: h, tail } -> case numbers h, uncons tail of
    [ id, minChain, pop, dropMs, ms ], Just { head: pairs, tail: rest } ->
      Just { id, minChain, pop, drop: dropMs, length: ms, pairs, boards: mapMaybe board rest }
    _, _ -> Nothing
  Nothing -> Nothing
  where
  -- a line for each board; one that cannot be read is left out
  board line = case fields line of
    [ name, end, score, moves, patches ] -> { e: _, s: _ } <$> fromString end <*> fromString score <#> \n ->
      { name, end: n.e, score: n.s, moves: mapMaybe move (split (Pattern ";") moves), patches: mapMaybe patch (split (Pattern ";") patches) }
    _ -> Nothing
  -- one move, and one patch; what cannot be read is left out
  move m = case numbers m of
    [ t, x, y, r, score ] -> Just { t, x, y, r, score }
    _ -> Nothing
  patch p = case split (Pattern ",") p of
    [ k, cells ] -> fromString k <#> \n -> { k: n, cells }
    _ -> Nothing
