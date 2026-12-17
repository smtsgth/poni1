-- | Pure game rules for one board.
module Jelly.Logic
  ( Env
  , Ev(..)
  , Action(..)
  , Step
  , newBoard
  , resetBoard
  , input
  , update
  , speed
  , childOf
  , grounded
  , ghostCells
  , fallOffset
  , inDanger
  , pairAt
  ) where

import Prelude

import Data.Array (any, concatMap, filter, foldl, length, mapMaybe, mapWithIndex, nub, null, replicate, snoc, sortBy, take, updateAt, (!!), (..))
import Data.Foldable (sum)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number (cos, sin)
import Data.Tuple (Tuple(..))
import Jelly.AI as AI
import Jelly.Core (Board, Cell, Grid, Pair, Phase(..), Piece, cellAt, colorAt, cols, dxOf, dyOf, emptyGrid, findGroups, garb, ix, newCell, nextRand, randoms, rows)

type Env = { pairs :: Array Pair, players :: Int, elapsed :: Number }

data Ev = EvMove | EvRotate | EvLock | EvChain Int | EvGarbage | EvLose | EvAttack Int

data Action = ALeft | ARight | ADown | ARotR | ARotL | AHard

derive instance eqAction :: Eq Action

type Step = { b :: Board, evs :: Array Ev }

-- | A step with no events.
quiet :: Board -> Step
quiet b = { b, evs: [] }

pairAt :: Env -> Int -> Pair
pairAt env i = fromMaybe { a: 0, b: 0 } (env.pairs !! i)

newBoard :: Int -> Maybe Int -> Int -> Board
newBoard idx cpu seed =
  { idx, cpu, grid: emptyGrid, cur: Nothing, phase: Idle, qi: 0, score: 0, chain: 0, maxChain: 0
  , acc: 0.0, lockT: 0.0, lockMoves: 0, soft: false, popT: 0.0, pending: 0, carry: 0
  , garbDone: false, alive: true, target: -1, parts: [], texts: [], ai: Nothing, seed
  }

resetBoard :: Env -> Board -> Step
resetBoard env b = spawn env (newBoard b.idx b.cpu b.seed)

setCell :: Int -> Int -> Maybe Cell -> Grid -> Grid
setCell x y v g = fromMaybe g (updateAt (ix x y) v g)

childOf :: Piece -> Tuple Int Int
childOf p = Tuple (p.x + dxOf p.r) (p.y + dyOf p.r)

free :: Grid -> Int -> Int -> Boolean
free g x y = x >= 0 && x < cols && y < rows && (y < 0 || isNothing (cellAt g x y))

fits :: Grid -> Piece -> Boolean
fits g p = let Tuple cx cy = childOf p in free g p.x p.y && free g cx cy

grounded :: Board -> Boolean
grounded b = case b.cur of
  Nothing -> true
  Just c -> not (fits b.grid c { y = c.y + 1 })

-- | The lowest empty row of column `x` (-1 when the column is full).
landRow :: Grid -> Int -> Int
landRow g x = go (-1)
  where
  go y = if y + 1 < rows && isNothing (cellAt g x (y + 1)) then go (y + 1) else y

-- | Where each jelly of the falling pair would land if dropped now, with its colour.
ghostCells :: Board -> Array { x :: Int, y :: Int, c :: Int }
ghostCells b = case b.cur of
  Nothing -> []
  Just cur ->
    let
      Tuple cx _ = childOf cur
      ly = landRow b.grid cur.x
    in
      if cur.x == cx then
        let Tuple lower upper = if cur.r == 0 then Tuple cur.a cur.b else Tuple cur.b cur.a
        in [ { x: cur.x, y: ly, c: lower }, { x: cur.x, y: ly - 1, c: upper } ]
      else [ { x: cur.x, y: ly, c: cur.a }, { x: cx, y: landRow b.grid cx, c: cur.b } ]

-- | How far, in rows, the falling pair has slid towards the next row.
fallOffset :: Env -> Board -> Number
fallOffset env b = if grounded b then 0.0 else min 1.0 (b.acc / speed env b)

-- | The stack has reached just below the spawn point.
inDanger :: Board -> Boolean
inDanger b = isJust (cellAt b.grid 2 2) || isJust (cellAt b.grid 2 3)

spawn :: Env -> Board -> Step
spawn env b =
  let
    p = pairAt env b.qi
    piece = { x: 2, y: 1, r: 0, a: p.a, b: p.b }
    b1 = b { qi = b.qi + 1, cur = Just piece, acc = 0.0, lockT = 0.0, lockMoves = 0, garbDone = false, chain = 0, soft = false }
  in
    if isJust (cellAt b.grid 2 1) then lose b1
    else
      let
        Tuple s' _ = nextRand b1.seed
        ai = map (\lv -> AI.plan lv b1.grid piece (pairAt env b1.qi) b1.seed) b1.cpu
      in
        quiet (b1 { phase = Fall, ai = ai, seed = s' })

lose :: Board -> Step
lose b = { b: b { alive = false, phase = Dead, cur = Nothing, ai = Nothing }, evs: [ EvLose ] }

touched :: Board -> Board
touched b = if grounded b && b.lockMoves < 15 then b { lockT = 0.0, lockMoves = b.lockMoves + 1 } else b

move :: Int -> Board -> Maybe Board
move d b = case b.cur of
  Just c | b.phase == Fall ->
    let p = c { x = c.x + d } in if fits b.grid p then Just (touched b { cur = Just p }) else Nothing
  _ -> Nothing

rotate :: Int -> Board -> Maybe Board
rotate dir b = case b.cur of
  Just c | b.phase == Fall ->
    let
      nr = (c.r + dir + 4) `mod` 4
      flip = (c.r + 2) `mod` 4
      tries =
        [ c { r = nr }
        , c { r = nr, x = c.x - dxOf nr }
        , c { r = nr, y = c.y - dyOf nr }
        , c { r = flip }
        , c { r = flip, y = c.y - 1 }
        ]
      ok = filter (\p -> p.y >= 0 && fits b.grid p) tries
    in
      case ok !! 0 of
        Just p -> Just (touched b { cur = Just p })
        Nothing -> Nothing
  _ -> Nothing

hardDrop :: Board -> Step
hardDrop b = case b.cur of
  Just _ | b.phase == Fall -> go b 0
  _ -> quiet b
  where
  go bb n =
    if grounded bb then lock bb { score = bb.score + n * 2 }
    else go (bb { cur = map (\c -> c { y = c.y + 1 }) bb.cur }) (n + 1)

input :: Action -> Boolean -> Board -> Step
input act rep b
  | not b.alive = quiet b
  | otherwise = case act of
      ALeft -> mv (move (-1) b) EvMove
      ARight -> mv (move 1 b) EvMove
      ADown -> quiet (b { soft = true })
      ARotR -> mv (rotate 1 b) EvRotate
      ARotL -> mv (rotate (-1) b) EvRotate
      AHard -> if rep then quiet b else hardDrop b
  where
  mv m ev = case m of
    Just b' -> { b: b', evs: [ ev ] }
    Nothing -> quiet b

lock :: Board -> Step
lock b = case b.cur of
  Nothing -> quiet b
  Just c ->
    let
      Tuple cx cy = childOf c
      g1 = if c.y >= 0 then setCell c.x c.y (Just (newCell c.a) { sq = 1.0 }) b.grid else b.grid
      g2 = if cy >= 0 then setCell cx cy (Just (newCell c.b) { sq = 1.0 }) g1 else g1
    in
      { b: b { grid = gravity g2, cur = Nothing, phase = Settle }, evs: [ EvLock ] }

-- | Compact every column downward; moved cells get a negative offset so they animate falling.
gravity :: Grid -> Grid
gravity g = map (\i -> fromMaybe Nothing (columns !! (i `mod` cols) >>= (_ !! (i / cols)))) (0 .. (cols * rows - 1))
  where
  columns = map column (0 .. (cols - 1))
  -- one column, top to bottom, cells settled at the bottom
  column x =
    let
      cells = mapMaybe (\y -> map (Tuple y) (cellAt g x y)) (0 .. (rows - 1))
      gap = rows - length cells
      settle k (Tuple oldY c) =
        let newY = gap + k
        in Just (if newY /= oldY then c { oy = c.oy - toNumber (newY - oldY), vy = 0.0 } else c)
    in
      replicate gap Nothing <> mapWithIndex settle cells

chainTable :: Array Int
chainTable = [ 0, 8, 16, 32, 64, 96, 128, 160, 192, 224, 256, 288, 320, 352, 384, 416, 448, 480, 512 ]

checkClear :: Env -> Board -> Step
checkClear env b =
  let
    gs = findGroups (colorAt b.grid)
  in
    if null gs then
      if b.pending > 0 && not b.garbDone then dropGarbage (b { garbDone = true, phase = Settle })
      else spawn env b
    else
      let
        chain = b.chain + 1
        n = sum (map length gs)
        colors = nub (map (\gp -> fromMaybe 0 (gp !! 0 >>= \i -> map _.c (cellAt b.grid (i `mod` cols) (i / cols)))) gs)
        bonus = fromMaybe 512 (chainTable !! (chain - 1))
          + sum (map (\gp -> if length gp > 4 then min 10 (length gp - 3) else 0) gs)
          + fromMaybe 24 ([ 0, 0, 3, 6, 12, 24 ] !! length colors)
        gained = n * 10 * max 1 bonus
        popOne g i =
          let
            x = i `mod` cols
            y = i / cols
            g1 = markPop x y g
            nb gg (Tuple qx qy) = case cellAt gg qx qy of
              Just q | q.c == garb && qy >= 1 -> markPop qx qy gg
              _ -> gg
          in
            foldl nb g1 [ Tuple (x + 1) y, Tuple (x - 1) y, Tuple x (y + 1), Tuple x (y - 1) ]
        g' = foldl popOne b.grid (concatMap identity gs)
        first = fromMaybe 0 (gs !! 0 >>= (_ !! 0))
        txt = { x: toNumber (first `mod` cols) + 0.5, y: toNumber (first / cols) - 0.5, t: 0.0, s: if chain > 1 then show chain <> "れんさ！" else "ぷるん！" }
        -- attack and offset
        total = gained + b.carry
        att0 = if env.players > 1 then total / 70 else 0
        carry = if env.players > 1 then total `mod` 70 else 0
        off = min b.pending att0
        att = att0 - off
        b1 = b
          { grid = g', chain = chain, maxChain = max b.maxChain chain, score = b.score + gained
          , texts = snoc b.texts txt, phase = Pop, popT = 0.0, carry = carry, pending = b.pending - off
          }
      in
        { b: b1, evs: [ EvChain chain ] <> (if att > 0 then [ EvAttack att ] else []) }
  where
  markPop x y g = case cellAt g x y of
    Just c -> setCell x y (Just c { pop = true }) g
    Nothing -> g

dropGarbage :: Board -> Step
dropGarbage b =
  let
    n = min b.pending 30
    rs = randoms b.seed (cols + cols)
    order = map (\(Tuple i _) -> i) (sortBy (comparing (\(Tuple _ r) -> r)) (map (\i -> Tuple i (fromMaybe 0.0 (rs !! i))) (0 .. (cols - 1))))
    extra = take (n `mod` cols) order
    count x = n / cols + (if any (_ == x) extra then 1 else 0)
    height g x = length (filter (\y -> isJust (cellAt g x y)) (0 .. (rows - 1)))
    addCol g x =
      let
        h = height g x
      in
        foldl (\gg k ->
          let
            y = rows - 1 - h - k
            jitter = fromMaybe 0.0 (rs !! (cols + x)) * 0.6
          in
            if y < 0 then gg else setCell x y (Just (newCell garb) { oy = -(toNumber rows) - jitter }) gg) g (0 .. (count x - 1))
    g' = foldl addCol b.grid (0 .. (cols - 1))
    Tuple s' _ = nextRand (b.seed + 7)
  in
    { b: b { grid = g', pending = b.pending - n, seed = s' }, evs: [ EvGarbage ] }

finishPop :: Board -> Board
finishPop b =
  let
    popped = filter (\i -> case cellAt b.grid (i `mod` cols) (i / cols) of
      Just c -> c.pop
      Nothing -> false) (0 .. (cols * rows - 1))
    mk acc i =
      let
        c = fromMaybe 0 (map _.c (cellAt b.grid (i `mod` cols) (i / cols)))
        x = toNumber (i `mod` cols) + 0.5
        y = toNumber (i / cols) - 0.5
        rs = randoms (acc.s + i * 97) 24
        ps = map (\k ->
          let
            a = fromMaybe 0.0 (rs !! (k * 3)) * 6.28
            v = 2.0 + fromMaybe 0.0 (rs !! (k * 3 + 1)) * 7.0
            rr = (8.0 + fromMaybe 0.0 (rs !! (k * 3 + 2)) * 14.0) / 120.0
          in
            { x, y, vx: cos a * v / 120.0, vy: (sin a * v - 4.0) / 120.0, l: 1.0, r: rr, c }) (0 .. 7)
      in
        { s: acc.s + 1, ps: acc.ps <> ps }
    res = foldl mk { s: b.seed, ps: [] } popped
    cleared = map (\m -> if maybe false _.pop m then Nothing else m) b.grid
  in
    b { grid = gravity cleared, parts = b.parts <> res.ps, phase = Settle, seed = res.s }


speed :: Env -> Board -> Number
speed env b =
  if b.soft then 40.0
  else
    let
      lvl = min 12 (if env.players > 1 then floor (env.elapsed / 25000.0) else b.score / 3000)
    in
      max 120.0 (800.0 - toNumber lvl * 55.0)

-- | Advance one board by dt milliseconds.
update :: Env -> Number -> Board -> Step
update env dt b0 =
  let
    k = dt / 16.0
    parts = filter (\p -> p.l > 0.0) (map (\p -> p { x = p.x + p.vx * k, y = p.y + p.vy * k, vy = p.vy + 0.5 / 120.0 * k, l = p.l - dt / 700.0 }) b0.parts)
    texts = filter (\t -> t.t < 1100.0) (map (\t -> t { t = t.t + dt }) b0.texts)
    grid = map (map (\c -> if c.sq > 0.0 then c { sq = max 0.0 (c.sq - dt / 420.0) } else c)) b0.grid
    b = b0 { parts = parts, texts = texts, grid = grid }
  in
    case b.phase of
      Fall ->
        let
          st = if isJust b.cpu then think dt b else quiet b
        in
          if st.b.phase /= Fall then st else appendEvs st.evs (fallTick env dt st.b)
      Settle ->
        let
          fall c
            | c.oy >= 0.0 = c
            | otherwise =
                let
                  vy = c.vy + dt * 0.00009
                  oy = c.oy + vy * dt
                in
                  if oy >= 0.0 then c { oy = 0.0, vy = 0.0, sq = 1.0 } else c { oy = oy, vy = vy }
          grid' = map (map fall) b.grid
          b' = b { grid = grid' }
        in
          if any (maybe false (\c -> c.oy < 0.0)) grid' then quiet b' else checkClear env b'
      Pop ->
        let
          t = b.popT + dt
        in
          if t > 520.0 then quiet (finishPop b { popT = t }) else quiet (b { popT = t })
      _ -> quiet b

appendEvs :: Array Ev -> Step -> Step
appendEvs evs st = st { evs = evs <> st.evs }

fallTick :: Env -> Number -> Board -> Step
fallTick env dt b0 =
  let
    gi = speed env b0
    b1 = if b0.soft && not (grounded b0) then b0 { lockT = 0.0 } else b0
    drop bb =
      if bb.acc >= gi then
        let
          bb' = bb { acc = bb.acc - gi }
        in
          drop (if grounded bb' then bb' else bb' { cur = map (\c -> c { y = c.y + 1 }) bb'.cur, score = bb'.score + (if bb'.soft then 1 else 0) })
      else bb
    b2 = drop (b1 { acc = b1.acc + dt })
  in
    if grounded b2 then
      let
        b3 = b2 { acc = 0.0, lockT = b2.lockT + dt }
      in
        if b3.lockT > (if b3.soft then 120.0 else 500.0) then lock b3 else quiet b3
    else quiet b2

think :: Number -> Board -> Step
think dt b = case b.ai, b.cur of
  Just a, Just c ->
    let
      t = a.t + dt
      stepMs = case b.cpu of
        Just 0 -> 260.0
        Just 1 -> 130.0
        _ -> 55.0
    in
      if t < stepMs then quiet (b { ai = Just a { t = t } })
      else
        let
          a0 = a { t = 0.0 }
        in
          if c.r /= a.r && a.tries < 6 then
            let
              d = (a.r - c.r + 4) `mod` 4
            in
              case rotate (if d == 3 then -1 else 1) b of
                Just b' -> quiet (b' { ai = Just a0 })
                Nothing -> quiet (b { ai = Just a0 { tries = a.tries + 1 } })
          else if c.x /= a.x && a.tries < 6 then
            case move (if a.x > c.x then 1 else -1) b of
              Just b' -> quiet (b' { ai = Just a0 })
              Nothing -> quiet (b { ai = Just a0 { tries = 6 } })
          else if b.cpu == Just 2 then hardDrop (b { ai = Nothing })
          else quiet (b { ai = Nothing, soft = true })
  _, _ -> quiet b
