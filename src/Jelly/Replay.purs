-- | Watching a board while it is played (`observe`), so that its game can be kept
-- | (`Jelly.Records`), and playing a kept game again (`step`). Both are pure.
module Jelly.Replay
  ( Tape, newTape, observe, finalChains
  , Cursor, newCursor, step, finalLog, finalBoard
  , writeQueues, readQueue
  ) where

import Prelude

import Data.Array (all, find, length, modifyAt, range, snoc, (!!))
import Data.Foldable (foldl)
import Data.Int (floor, fromString, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits (singleton, toCharArray)
import Jelly.Config (chainCounts, replayMoveShare)
import Jelly.Core (Board, Grid, Pair, Phase(..), coloursOf, newCell, pairsOf, spawnX, spawnY)
import Jelly.Logic (Env, Ev(..), Step, lock, update)
import Jelly.Records (BoardLog)

-- ---- recording ----

-- | What has been seen of one board so far: its log for the replay and its numbers for the
-- | records. `turn` is the garbage sent since the pair in hand was set down.
type Tape =
  { log :: BoardLog
  , qi :: Int
  , popped :: Int, sent :: Int, turn :: Int, big :: Int, groups :: Int, clears :: Int
  , chains :: Array Int -- chains counted by length, from 1
  , chain :: Int -- the length of the chain now running
  , garbage :: Boolean -- garbage has fallen since the last note of the grid
  }

-- | An empty tape for the board of this name.
newTape :: String -> Tape
newTape name =
  { log: { name, end: -1, score: 0, moves: [], patches: [] }, qi: 0
  , popped: 0, sent: 0, turn: 0, big: 0, groups: 0, clears: 0
  , chains: map (const 0) (range 1 chainCounts), chain: 0, garbage: false
  }

-- | Note what a board did: `evs` happened `now` ms into the game and left it as `b`.
observe :: Int -> Array Ev -> Board -> Tape -> Tape
observe now evs b t0 =
  let
    t = foldl event t0 evs
  in
    -- (another count: a new pair has appeared)
    if b.qi == t.qi then t else spawned t
  where
  event t = case _ of
    EvLock p -> t { log = t.log { moves = snoc t.log.moves { t: now, x: p.x, y: p.y, r: p.r, score: b.score } } }
    EvPop n groups -> t { popped = t.popped + n, groups = max t.groups groups }
    EvChain c -> t { chain = c }
    EvAttack n -> t { sent = t.sent + n, turn = t.turn + n, big = max t.big (t.turn + n) }
    EvGarbage -> t { garbage = true }
    EvLose -> noted ((counted t) { log = t.log { end = now } })
    _ -> t
  spawned t =
    let
      t' = noted (counted t)
      -- everything gone after a pop (the first pair of a game finds the board empty too)
      cleared = t.chain > 0 && all isNothing b.grid
    in
      t' { qi = b.qi, turn = 0, clears = t'.clears + (if cleared then 1 else 0) }
  -- the chain that has just ended goes into the count of its length
  counted t = t { chain = 0, chains = finalChains t }
  noted t =
    if not t.garbage then t
    else t { garbage = false, log = t.log { patches = snoc t.log.patches { k: length t.log.moves, cells: writeGrid b.grid } } }

-- | The chains counted by length, with the one now running (if any) counted in.
finalChains :: Tape -> Array Int
finalChains t =
  if t.chain <= 0 then t.chains
  else fromMaybe t.chains (modifyAt (min t.chain chainCounts - 1) (_ + 1) t.chains)

-- | A grid as text: "." for an empty cell, else the colour's number.
writeGrid :: Grid -> String
writeGrid = joinWith "" <<< map (maybe "." (show <<< _.c))

-- | Read it back; every jelly rests in its place.
readGrid :: String -> Grid
readGrid = map (\ch -> map newCell (fromString (singleton ch))) <<< toCharArray

-- | A queue as text, two colour numbers for each pair.
writePairs :: Array Pair -> String
writePairs = joinWith "" <<< map show <<< coloursOf

-- | Read it back.
readPairs :: String -> Array Pair
readPairs = pairsOf <<< map (fromMaybe 0 <<< fromString <<< singleton) <<< toCharArray

-- | The boards' queues of pairs as text, a comma between boards.
writeQueues :: Array (Array Pair) -> String
writeQueues = joinWith "," <<< map writePairs

-- | The queue of board `i`. An older replay holds one queue, which every board drew from.
readQueue :: Int -> String -> Array Pair
readQueue i s =
  let
    queues = split (Pattern ",") s
  in
    readPairs (fromMaybe s (queues !! i))

-- ---- playing again ----

-- | Where one board of a replay stands: the next move, and when its pair appeared.
type Cursor = { k :: Int, since :: Int }

-- | At the beginning.
newCursor :: Cursor
newCursor = { k: 0, since: 0 }

-- | The log of a board, with how it stood when the game finished.
finalLog :: Board -> Tape -> BoardLog
finalLog b t = t.log { score = b.score, patches = snoc t.log.patches { k: -1, cells: writeGrid b.grid } }

-- | A replayed board as the game left it: a chain that was still running then stays there.
finalBoard :: BoardLog -> Board -> Board
finalBoard log b =
  (patched log (-1) b) { score = log.score, cur = Nothing, phase = if log.end >= 0 then Dead else Idle, alive = log.end < 0 }

-- | A board `dt` ms on, `now` ms into the replayed game. The pair in hand is carried to the
-- | place the log gives and set down there at its time; the rules do the rest.
step :: Env -> Number -> Int -> BoardLog -> Cursor -> Board -> { s :: Step, cursor :: Cursor }
step env dt now log cur b
  | not b.alive = { s: idle env dt b, cursor: cur }
  | b.phase /= Fall =
      let
        s = update env dt b
      in
        if s.b.phase == Fall then { s: s { b = patched log cur.k s.b }, cursor: cur { since = now } }
        else if not s.b.alive then { s: s { b = patched log cur.k s.b }, cursor: cur }
        else { s, cursor: cur }
  | otherwise = case log.moves !! cur.k of
      Just m
        | now >= m.t ->
            let
              s = lock b { cur = map (_ { x = m.x, y = m.y, r = m.r }) b.cur, score = m.score }
            in
              { s, cursor: cur { k = cur.k + 1 } }
        | otherwise ->
            let
              f = toNumber (now - cur.since) / toNumber (max 1 (m.t - cur.since))
              -- first across and round, then down
              across = min 1.0 (f / replayMoveShare)
              down = max 0.0 ((f - replayMoveShare) / (1.0 - replayMoveShare))
              toward from to share = from + floor (toNumber (to - from) * share + 0.5)
              r = if f > replayMoveShare / 2.0 then m.r else 0
              carried = b { cur = map (_ { x = toward spawnX m.x across, y = toward spawnY m.y down, r = r }) b.cur }
            in
              { s: idle env dt carried, cursor: cur }
      Nothing
        | log.end >= 0 && now >= log.end ->
            { s: { b: (patched log cur.k b) { alive = false, phase = Dead, cur = Nothing }, evs: [ EvLose ] }, cursor: cur }
        | otherwise -> { s: idle env dt b, cursor: cur }

-- | Move on only what flies about a board.
idle :: Env -> Number -> Board -> Step
idle env dt b =
  let
    s = update env dt b { phase = Idle }
  in
    s { b = s.b { phase = b.phase } }

-- | The board with the garbage that had fallen on it when move `k` began, if any did.
patched :: BoardLog -> Int -> Board -> Board
patched log k b = case find (\p -> p.k == k) log.patches of
  Just p -> b { grid = readGrid p.cells }
  Nothing -> b
