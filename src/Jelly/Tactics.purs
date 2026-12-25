-- | The tactical eyes, and the CPU that decides with them.
-- |
-- | For every place the pair can get to, it looks at the board that place leaves: which
-- | chains one, two or three more jellies of a colour would set off, what would still be
-- | left after the biggest (a second chain), and which small attack would keep the main one.
-- | It looks at the other board the same way, with the chain still running there. These
-- | numbers are rated by a network that learnt from who won games against itself and the
-- | other CPUs (戦術 CPU), or by plain weights (the ordinary CPUs with 戦術の目).
-- |
-- | The boards are read as bit planes, many times faster than walking a grid. The rules are
-- | those of `Jelly.Logic`.
module Jelly.Tactics
  ( Sight, Watched, Hand, Judge, Choice, After, Bits, Plane, choices, plan, nNumbers, netRate, linearRate
  ) where

import Prelude

import Data.Array (concatMap, filter, foldl, length, range, snoc, sortBy, take, unsafeIndex, (!!))
import Data.Int (toNumber)
import Data.Int.Bits (complement, shl, zshr, (.&.), (.|.))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (sqrt)
import Data.Tuple (Tuple(..))
import FFI.Floats (layers)
import Jelly.Config (chainBonus, chainBonusMax, colourBonus, colourBonusMax, groupBonusMax, groupSize, pointsPerGarbage, pointsPerJelly)
import Jelly.Core (Pair, cols, garb, nColors, nextRand, rows)
import Partial.Unsafe (unsafePartial)

-- ---- planes of cells ----

-- | A set of cells. Column x is the lower or upper half of `a` (x = 0, 1), `b` or `c`; bit h
-- | of a half is the cell h rows above the floor, bit 12 the hidden row.
type Plane = { a :: Int, b :: Int, c :: Int }

-- | The cells of each colour and of garbage.
type Bits = { p0 :: Plane, p1 :: Plane, p2 :: Plane, p3 :: Plane, gp :: Plane }

none :: Plane
none = { a: 0, b: 0, c: 0 }

-- | The bits of rows 0 to 12 of both halves, and of the visible rows 0 to 11.
allRows :: Int
allRows = 0x1FFF1FFF

visibleBits :: Plane
visibleBits = { a: 0x0FFF0FFF, b: 0x0FFF0FFF, c: 0x0FFF0FFF }

orP :: Plane -> Plane -> Plane
orP m n = { a: m.a .|. n.a, b: m.b .|. n.b, c: m.c .|. n.c }

andP :: Plane -> Plane -> Plane
andP m n = { a: m.a .&. n.a, b: m.b .&. n.b, c: m.c .&. n.c }

without :: Plane -> Plane -> Plane
without m n = { a: m.a .&. complement n.a, b: m.b .&. complement n.b, c: m.c .&. complement n.c }

upP :: Plane -> Plane
upP m = { a: (m.a `shl` 1) .&. allRows, b: (m.b `shl` 1) .&. allRows, c: (m.c `shl` 1) .&. allRows }

downP :: Plane -> Plane
downP m = { a: (m.a `zshr` 1) .&. allRows, b: (m.b `zshr` 1) .&. allRows, c: (m.c `zshr` 1) .&. allRows }

rightP :: Plane -> Plane
rightP m = { a: m.a `shl` 16, b: (m.b `shl` 16) .|. (m.a `zshr` 16), c: (m.c `shl` 16) .|. (m.b `zshr` 16) }

leftP :: Plane -> Plane
leftP m = { a: (m.a `zshr` 16) .|. (m.b `shl` 16), b: (m.b `zshr` 16) .|. (m.c `shl` 16), c: m.c `zshr` 16 }

empty :: Plane -> Boolean
empty m = (m.a .|. m.b .|. m.c) == 0

samePlane :: Plane -> Plane -> Boolean
samePlane m n = m.a == n.a && m.b == n.b && m.c == n.c

bitsIn :: Int -> Int
bitsIn v =
  let
    x = v - ((v `zshr` 1) .&. 0x55555555)
    y = (x .&. 0x33333333) + ((x `zshr` 2) .&. 0x33333333)
    z = (y + (y `zshr` 4)) .&. 0x0F0F0F0F
    w = z + (z `zshr` 8)
  in
    (w + (w `zshr` 16)) .&. 0x3F

countP :: Plane -> Int
countP m = bitsIn m.a + bitsIn m.b + bitsIn m.c

-- | The neighbours of a set of cells.
around :: Plane -> Plane
around m = orP (orP (upP m) (downP m)) (orP (leftP m) (rightP m))

-- | The cells of `mask` joined to `seed`.
flood :: Plane -> Plane -> Plane
flood seed mask =
  let
    n = andP (orP seed (around seed)) mask
  in
    if samePlane n seed then seed else flood n mask

-- | The cells of column x given its bits.
column :: Int -> Int -> Plane
column x v = case x of
  0 -> { a: v, b: 0, c: 0 }
  1 -> { a: v `shl` 16, b: 0, c: 0 }
  2 -> { a: 0, b: v, c: 0 }
  3 -> { a: 0, b: v `shl` 16, c: 0 }
  4 -> { a: 0, b: 0, c: v }
  _ -> { a: 0, b: 0, c: v `shl` 16 }

-- | One cell, and `k` cells standing on each other from height h.
cellP :: Int -> Int -> Plane
cellP x h = column x (1 `shl` h)

runP :: Int -> Int -> Int -> Plane
runP x h k = column x (((1 `shl` k) - 1) `shl` h)

-- | The lowest set bit of a plane, alone.
lowest :: Plane -> Plane
lowest m
  | m.a /= 0 = { a: m.a .&. negate m.a, b: 0, c: 0 }
  | m.b /= 0 = { a: 0, b: m.b .&. negate m.b, c: 0 }
  | otherwise = { a: 0, b: 0, c: m.c .&. negate m.c }

colour :: Bits -> Int -> Plane
colour b = case _ of
  0 -> b.p0
  1 -> b.p1
  2 -> b.p2
  _ -> b.p3

addColour :: Bits -> Int -> Plane -> Bits
addColour b c m = case c of
  0 -> b { p0 = orP b.p0 m }
  1 -> b { p1 = orP b.p1 m }
  2 -> b { p2 = orP b.p2 m }
  _ -> b { p3 = orP b.p3 m }

occupied :: Bits -> Plane
occupied b = orP (orP (orP b.p0 b.p1) (orP b.p2 b.p3)) b.gp

-- | How high each column stands.
heightsOf :: Bits -> Array Int
heightsOf b =
  let
    o = occupied b
  in
    [ bitsIn (o.a .&. 0xFFFF), bitsIn (o.a `zshr` 16), bitsIn (o.b .&. 0xFFFF), bitsIn (o.b `zshr` 16), bitsIn (o.c .&. 0xFFFF), bitsIn (o.c `zshr` 16) ]

at6 :: Array Int -> Int -> Int
at6 h x = fromMaybe 0 (h !! x)

-- | The cells of a grid, stacked in their columns (empty ones are skipped, so cells that
-- | are about to go can be left out and the rest still fall into place).
fromCells :: Array Int -> Bits
fromCells g = foldl stack { p0: none, p1: none, p2: none, p3: none, gp: none } (range 0 (cols - 1))
  where
  stack b x = go b x (rows - 1) 0
  go b x y h
    | y < 0 = b
    | otherwise =
        let
          c = fromMaybe (-1) (g !! (y * cols + x))
        in
          if c < 0 then go b x (y - 1) h
          else go (if c == garb then b { gp = orP b.gp (cellP x h) } else addColour b c (cellP x h)) x (y - 1) (h + 1)

-- ---- the rules ----

-- | Cells of one colour (only visible ones are given) in groups of `groupSize` or more: every
-- | such group has a cell with three neighbours, or two neighbouring cells with two, so
-- | joining from those finds them all.
vanishing :: Plane -> Plane
vanishing m =
  let
    u = andP m (upP m)
    d = andP m (downP m)
    l = andP m (leftP m)
    r = andP m (rightP m)
    ud = andP u d
    lr = andP l r
    uod = orP u d
    lor = orP l r
    three = orP (andP ud lor) (andP lr uod)
    two = orP (orP ud lr) (andP uod lor)
    seed = orP three (orP (andP two (upP two)) (andP two (leftP two)))
  in
    if empty seed then seed else flood seed m

-- | The groups of a set of cells: how many, and the bonus their sizes earn.
groups :: Plane -> { n :: Int, bonus :: Int }
groups = go 0 0
  where
  go n bonus left
    | empty left = { n, bonus }
    | otherwise =
        let
          g = flood (lowest left) left
          s = countP g
        in
          go (n + 1) (bonus + sizeBonus s) (without left g)

sizeBonus :: Int -> Int
sizeBonus s = if s > groupSize then min groupBonusMax (s - (groupSize - 1)) else 0

-- | A column without the cells of `gone`, those above them moved down.
squeeze :: Int -> Int -> Int
squeeze v gone =
  if gone == 0 then v
  else
    let
      low = gone .&. negate gone
      under = low - 1
    in
      squeeze ((v .&. under) .|. ((v `zshr` 1) .&. complement under)) ((gone .&. complement low) `zshr` 1)

squeezeP :: Plane -> Plane -> Plane
squeezeP m gone =
  { a: squeeze (m.a .&. 0xFFFF) (gone.a .&. 0xFFFF) .|. (squeeze (m.a `zshr` 16) (gone.a `zshr` 16) `shl` 16)
  , b: squeeze (m.b .&. 0xFFFF) (gone.b .&. 0xFFFF) .|. (squeeze (m.b `zshr` 16) (gone.b `zshr` 16) `shl` 16)
  , c: squeeze (m.c .&. 0xFFFF) (gone.c .&. 0xFFFF) .|. (squeeze (m.c `zshr` 16) (gone.c `zshr` 16) `shl` 16)
  }

-- | How far the cells of a column fall when `gone` leaves it: the gone cells under the
-- | highest one that stays.
dropOf :: Int -> Int -> Int
dropOf occ gone =
  let
    kept = occ .&. complement gone
  in
    if gone == 0 || kept == 0 then 0
    else
      let
        s1 = kept .|. (kept `zshr` 1)
        s2 = s1 .|. (s1 `zshr` 2)
        s3 = s2 .|. (s2 `zshr` 4)
        s4 = s3 .|. (s3 `zshr` 8)
      in
        bitsIn (gone .&. (s4 `zshr` 1))

-- | A link of a chain: what is left, what it scored, and how long it takes on screen.
type Link = { board :: Bits, points :: Int, extra :: Int, frames :: Int }

-- | Frames (60 a second) a pop takes, and settling by the longest fall; the game as it starts.
popFrames :: Int
popFrames = 32

fallFrames :: Array Int
fallFrames = [ 1, 9, 13, 15, 18, 20, 22, 24, 25, 27, 28, 30, 31, 32 ]

-- | One link, after `done` of them: every group of four or more goes (or only those of
-- | colour `only`, when it is one), with the garbage beside them. Nothing when none goes.
popLink :: Bits -> Int -> Int -> Maybe Link
popLink b only done =
  let
    vanish c = if only >= 0 && c /= only then none else vanishing (andP (colour b c) visibleBits)
    v0 = vanish 0
    v1 = vanish 1
    v2 = vanish 2
    v3 = vanish 3
    gone = orP (orP v0 v1) (orP v2 v3)
  in
    if empty gone then Nothing
    else
      let
        tally acc v =
          let
            k = countP v
          in
            if k == 0 then acc
            else
              let
                gs = if k < 2 * groupSize then { n: 1, bonus: sizeBonus k } else groups v
              in
                { n: acc.n + k, colours: acc.colours + 1, groups: acc.groups + gs.n, bonus: acc.bonus + gs.bonus }
        t = tally (tally (tally (tally { n: 0, colours: 0, groups: 0, bonus: 0 } v0) v1) v2) v3
        bonus = fromMaybe chainBonusMax (chainBonus !! done) + t.bonus + fromMaybe colourBonusMax (colourBonus !! t.colours)
        out = orP gone (andP (andP (around gone) b.gp) visibleBits)
        occ = occupied b
        fall m n = max (dropOf (m .&. 0xFFFF) (n .&. 0xFFFF)) (dropOf (m `zshr` 16) (n `zshr` 16))
        far = max (fall occ.a out.a) (max (fall occ.b out.b) (fall occ.c out.c))
      in
        Just
          { board: { p0: squeezeP b.p0 out, p1: squeezeP b.p1 out, p2: squeezeP b.p2 out, p3: squeezeP b.p3 out, gp: squeezeP b.gp out }
          , points: pointsPerJelly * t.n * max 1 bonus
          , extra: t.groups - 1
          , frames: popFrames + fromMaybe popFrames (fallFrames !! far)
          }

type Chain = { board :: Bits, chain :: Int, points :: Int, extra :: Int, frames :: Int }

-- | Pop until nothing more goes, after `done` links. The first link may be of colour `only`.
runChain :: Bits -> Int -> Int -> Chain
runChain b0 only0 done = go { board: b0, chain: done, points: 0, extra: 0, frames: 0 } only0
  where
  go acc only = case popLink acc.board only acc.chain of
    Nothing -> acc
    Just l -> go { board: l.board, chain: acc.chain + 1, points: acc.points + l.points, extra: acc.extra + l.extra, frames: acc.frames + l.frames } (-1)

-- ---- what a board offers ----

-- | A chain that `k` jellies of one colour on one column would set off: the garbage it is
-- | worth, its links, the groups beyond one in them, and the board left.
type Trigger = { g :: Number, l :: Int, x :: Int, k :: Int, after :: Bits }

garbageOf :: Int -> Number
garbageOf points = toNumber points / toNumber pointsPerGarbage

-- | Every column and colour where one to `most` jellies set something off (the fewest that do).
triggers :: Bits -> Array Int -> Int -> Int -> Array Trigger
triggers b h most minChain = concatMap (\x -> if at6 h x > rows - 2 then [] else concatMap (one x (at6 h x)) (range 0 (nColors - 1))) (range 0 (cols - 1))
  where
  one x top c =
    let
      m = andP (colour b c) visibleBits
      go k
        | k > most || top + k > rows - 1 = []
        | otherwise =
            let
              new = runP x top k
            in
              if empty (andP (around new) m) || countP (flood new (orP m new)) < groupSize then go (k + 1)
              else
                let
                  r = runChain (addColour b c new) c 0
                in
                  [ { g: if r.chain < minChain then 0.0 else garbageOf r.points, l: r.chain, x: r.extra, k, after: r.board } ]
    in
      go 1

-- | The biggest of the triggers that take at most `k` jellies (the first of equals).
bestOf :: Int -> Array Trigger -> Maybe Trigger
bestOf k = foldl pick Nothing
  where
  pick best t = if t.k <= k && t.g > maybe 0.0 _.g best then Just t else best

type Eyes =
  { h :: Array Int, maxh :: Int, total :: Int, gar :: Int, horiz :: Int, vert :: Int, twos :: Int, threes :: Int, ways :: Int
  , g1 :: Number, g2 :: Number, g3 :: Number, restG :: Number, subG :: Number, keepG :: Number
  , l1 :: Int, l2 :: Int, l3 :: Int, x1 :: Int, x2 :: Int, restL :: Int, subL :: Int
  }

-- | A small attack worth at least this many garbage jellies counts (`Eyes.subG`).
smallAttack :: Number
smallAttack = 2.0

-- | Read a board.
look :: Bits -> Int -> Eyes
look b minChain =
  let
    h = heightsOf b
    ts = triggers b h 3 minChain
    b1 = bestOf 1 ts
    b2 = bestOf 2 ts
    b3 = bestOf 3 ts
    rest = b2 >>= \w -> bestOf 2 (triggers w.after (heightsOf w.after) 2 minChain)
    singles = filter (\t -> t.k == 1) ts
    ways = length (filter (\t -> t.l > 1) singles)
    -- each different small attack, and the most it leaves ready
    sub = foldl subStep { seen: [], g: 0.0, keep: 0.0, l: 0 } singles
    subStep acc t =
      if t.g < smallAttack then acc
      else
        let
          o = occupied t.after
        in
          if maybe false (const true) (foldl (\f s -> if s.g == t.g && samePlane s.o o then Just true else f) Nothing acc.seen) then acc
          else
            let
              keep = maybe 0.0 _.g (bestOf 2 (triggers t.after (heightsOf t.after) 2 minChain))
              acc1 = acc { seen = snoc acc.seen { g: t.g, o } }
            in
              if keep > acc.keep || (keep == acc.keep && t.g > acc.g) then acc1 { g = t.g, keep = keep, l = t.l } else acc1
    shape = foldl colourShape { horiz: 0, vert: 0, twos: 0, threes: 0 } (range 0 (nColors - 1))
    colourShape acc c =
      let
        m = andP (colour b c) visibleBits
        sizes s left =
          if empty left then s
          else
            let
              g = flood (lowest left) left
              n = countP g
            in
              sizes (if n == 2 then s { twos = s.twos + 1 } else if n == 3 then s { threes = s.threes + 1 } else s) (without left g)
      in
        sizes (acc { horiz = acc.horiz + countP (andP m (rightP m)), vert = acc.vert + countP (andP m (upP m)) }) m
  in
    { h
    , maxh: foldl max 0 h
    , total: foldl (+) 0 h
    , gar: countP (andP b.gp visibleBits)
    , horiz: shape.horiz
    , vert: shape.vert
    , twos: shape.twos
    , threes: shape.threes
    , ways
    , g1: maybe 0.0 _.g b1
    , g2: maybe 0.0 _.g b2
    , g3: maybe 0.0 _.g b3
    , restG: maybe 0.0 _.g rest
    , subG: sub.g
    , keepG: sub.keep
    , l1: maybe 0 _.l b1
    , l2: maybe 0 _.l b2
    , l3: maybe 0 _.l b3
    , x1: maybe 0 _.x b1
    , x2: maybe 0 _.x b2
    , restL: maybe 0 _.l rest
    , subL: sub.l
    }

-- ---- the other board ----

-- | What is seen of the other board: its cells (those popping left out), whether it is
-- | settling after a pair, the links so far, garbage waiting for it, its score not yet
-- | turned into garbage, and the frames until its next link.
type Watched = { cells :: Array Int, settling :: Boolean, chain :: Int, pending :: Int, carry :: Int, frames :: Int }

type Rival = { eyes :: Eyes, incoming :: Int, pend :: Int, frames :: Int }

-- | The other board with its running chain seen to the end.
rivalOf :: Int -> Maybe Watched -> Rival
rivalOf minChain = case _ of
  Nothing -> { eyes: look (fromCells []) minChain, incoming: 0, pend: 0, frames: 0 }
  Just w ->
    let
      b = fromCells w.cells
      r = if w.settling then runChain b (-1) w.chain else { board: b, chain: w.chain, points: 0, extra: 0, frames: 0 }
      future = if r.points > 0 then (r.points + w.carry) / pointsPerGarbage else 0
    in
      { eyes: look r.board minChain
      , incoming: max 0 (future - w.pending)
      , pend: max 0 (w.pending - future)
      , frames: if w.settling && (w.chain > 0 || r.chain > w.chain) then w.frames + r.frames else 0
      }

-- ---- the numbers for a place ----

-- | How many numbers describe a place (`numbers`).
nNumbers :: Int
nNumbers = 63

-- | What one's own side of the matter is: the board's cells, garbage waiting, score not yet
-- | turned into garbage, whether there is anyone to send to, and 連鎖縛り.
type Sight = { cells :: Array Int, pending :: Int, carry :: Int, versus :: Boolean, minChain :: Int, rival :: Maybe Watched }

-- | A board after the pair has landed and popped, with what that leaves over.
type After = { board :: Bits, pend :: Int, carry :: Int, attack :: Int, chain :: Int, off :: Int, frames :: Int, lost :: Boolean }

-- | The falling pair: where it is, how it is turned, and the keys it has pressed.
type Hand = { x :: Int, y :: Int, r :: Int, tries :: Int, presses :: Int }

-- | Where a pair lands when it drops at column x turned r, and what follows.
landing :: Sight -> Bits -> Int -> Int -> Pair -> Int -> Int -> After
landing sight from pending carry pr x r =
  let
    h = heightsOf from
    cx = x + dxOf r
    put =
      if r == 0 || r == 2 then
        let
          under = if r == 0 then pr.a else pr.b
          over = if r == 0 then pr.b else pr.a
          top = at6 h x
        in
          if top > rows - 2 then from else addColour (addColour from under (cellP x top)) over (cellP x (top + 1))
      else if at6 h x > rows - 1 || at6 h cx > rows - 1 then from
      else addColour (addColour from pr.a (cellP x (at6 h x))) pr.b (cellP cx (at6 h cx))
    c = runChain put (-1) 0
    total = if sight.versus then (c.points + carry) / pointsPerGarbage else 0
    off = min total pending
    attack = if c.chain >= sight.minChain then total - off else 0
  in
    { board: c.board
    , pend: pending - off
    , carry: if sight.versus then (c.points + carry) `mod` pointsPerGarbage else 0
    , attack
    , chain: c.chain
    , off
    , frames: c.frames
    , lost: not (empty (andP (occupied c.board) (cellP 2 (rows - 2))))
    }

sg :: Number -> Number
sg g = sqrt (min g 144.0) / 6.0

-- | The numbers for the board `a` leaves, in the order the network learnt them.
numbers :: Sight -> Rival -> After -> Array Number
numbers sight v a =
  let
    e = look a.board sight.minChain
    o = v.eyes
    n = toNumber
    h x = n (at6 e.h x) / 12.0
    h2 = at6 e.h 2
    oh2 = at6 o.h 2
    coming = n (a.pend + v.incoming)
    room = max 1.0 (n ((12 - h2) * 6 - 2))
    opend = n (v.pend + a.attack)
    oroom = max 1.0 (n ((12 - oh2) * 6 - 2))
    atk = sg (n a.attack)
    og = sg o.g2
    uneven = foldl (\s x -> s + absInt (at6 e.h x - at6 e.h (x + 1))) 0 (range 0 (cols - 2))
    flag p = if p then 1.0 else 0.0
  in
    [ sg e.g1, sg e.g2, sg e.g3, n e.l1 / 6.0, n e.l2 / 6.0, n e.l3 / 6.0, n e.x1 / 3.0, n e.x2 / 3.0
    , sg e.restG, n e.restL / 4.0, sg e.subG, sg e.keepG, n e.subL / 3.0, n e.ways / 6.0
    , h 0, h 1, h 2, h 3, h 4, h 5, flag (h2 >= 9), flag (h2 >= 10), h 2 * h 2
    , n e.maxh / 12.0, n e.total / 72.0, n e.gar / 30.0, n e.horiz / 16.0, n e.vert / 16.0, n e.twos / 10.0, n e.threes / 6.0, n uneven / 24.0
    , atk, n a.off / 15.0, n a.chain / 6.0, n a.frames / 200.0
    , n a.pend / 30.0, min 2.0 (coming / room), flag (coming > 0.0 && e.g1 >= coming), flag (coming > 0.0 && e.g2 >= coming)
    , sg (n v.incoming), if v.incoming > 0 then n v.frames / 200.0 else 0.0
    , sg o.g1, sg o.g2, sg o.g3, n o.l2 / 6.0, sg o.restG, n o.ways / 6.0
    , n oh2 / 12.0, n o.maxh / 12.0, n o.total / 72.0, n o.gar / 30.0, (n oh2 / 12.0) * (n oh2 / 12.0)
    , opend / 30.0, min 2.0 (opend / oroom), og - sg e.g2
    , atk * (n oh2 / 12.0) * (n oh2 / 12.0) * 4.0, atk * og, sg e.g1 * og, sg e.g2 * og, sg e.g2 * sg (n v.incoming), sg e.subG * og
    , flag a.lost, 1.0
    ]

absInt :: Int -> Int
absInt k = if k < 0 then negate k else k

-- ---- getting there ----

dxOf :: Int -> Int
dxOf = case _ of
  1 -> 1
  3 -> -1
  _ -> 0

dyOf :: Int -> Int
dyOf = case _ of
  0 -> -1
  2 -> 1
  _ -> 0

-- | Keys a CPU presses for one pair at most (a pair boxed in can turn back and forth for ever).
maxPresses :: Int
maxPresses = 12

-- | Turns the game allows to fail before the CPU gives up (`Jelly.Config.maxTries`).
maxBlocked :: Int
maxBlocked = 6

fitsAt :: Array Int -> Int -> Int -> Int -> Boolean
fitsAt h x y r = open x y && open (x + dxOf r) (y + dyOf r)
  where
  open cx cy = cx >= 0 && cx < cols && cy < rows && (cy < 0 || cy < rows - at6 h cx)

-- | Where the pair really drops when the CPU presses its keys for column x turned r: turns
-- | first, with the game's nudges (`Jelly.Logic.rotate`), then sideways.
drive :: Array Int -> Hand -> Int -> Int -> { x :: Int, r :: Int }
drive h hand wx wr = turn hand
  where
  turn s
    | s.r /= wr && s.tries < maxBlocked && s.presses < maxPresses =
        let
          dir = if (wr - s.r + 4) `mod` 4 == 3 then -1 else 1
          nr = (s.r + dir + 4) `mod` 4
          flip = (s.r + 2) `mod` 4
          spots =
            [ { x: s.x, y: s.y, r: nr }, { x: s.x - dxOf nr, y: s.y, r: nr }, { x: s.x, y: s.y - dyOf nr, r: nr }
            , { x: s.x, y: s.y, r: flip }, { x: s.x, y: s.y - 1, r: flip } ]
        in
          case filter (\p -> p.y >= 0 && fitsAt h p.x p.y p.r) spots !! 0 of
            Just p -> turn s { x = p.x, y = p.y, r = p.r, presses = s.presses + 1 }
            Nothing -> turn s { tries = s.tries + 1, presses = s.presses + 1 }
    | otherwise = move s
  move s
    | s.x /= wx && s.tries < maxBlocked && s.presses < maxPresses =
        let
          d = if wx > s.x then 1 else -1
        in
          if fitsAt h (s.x + d) s.y s.r then move s { x = s.x + d, presses = s.presses + 1 }
          else { x: s.x, r: s.r }
    | otherwise = { x: s.x, r: s.r }

-- | Every turn and column, in the game's order.
targets :: Array { x :: Int, r :: Int }
targets = concatMap (\r -> map (\x -> { x, r }) (filter (\x -> x + dxOf r >= 0 && x + dxOf r < cols) (range 0 (cols - 1)))) (range 0 3)

-- ---- choosing ----

-- | How to judge: the rating of a place's numbers, how many of the best places are looked
-- | into with the next pair (0 = none) and how much that counts, and the noise added.
type Judge = { rate :: Array Number -> Number, deep :: Int, mix :: Number, noise :: Number }

-- | The rating of a place that loses at once.
losing :: Number
losing = -1.0e6

-- | What the next pair could make of a board (after the garbage waiting has come down).
afterNext :: Judge -> Sight -> Rival -> After -> Pair -> Number
afterNext judge sight v0 a nx =
  let
    v = v0 { pend = v0.pend + a.attack }
    n = min 30 a.pend
    dropped = if a.pend > 0 then rain n a.board else a.board
    pend = if a.pend > 0 then a.pend - n else a.pend
    h = heightsOf dropped
    step best t =
      let
        m = drive h { x: 2, y: 1, r: 0, tries: 0, presses: 0 } t.x t.r
        after = landing sight dropped pend a.carry nx m.x m.r
      in
        if after.lost then best else max best (judge.rate (numbers sight v after))
  in
    if a.pend > 0 && not (empty (andP (occupied dropped) (cellP 2 (rows - 2)))) then losing
    else foldl step losing targets

-- | Garbage as it would come down, the odd ones left in a fixed order of columns.
rain :: Int -> Bits -> Bits
rain n b = foldl pour b (range 0 (cols - 1))
  where
  h = heightsOf b
  pour acc i =
    let
      x = fromMaybe 0 ([ 0, 5, 1, 4, 3, 2 ] !! i)
      k = n / cols + (if i < n `mod` cols then 1 else 0)
      top = at6 h x
      room = min k (rows - top)
    in
      if room <= 0 then acc else acc { gp = orP acc.gp (runP x top room) }

-- | One place the pair can get to: the turn and column to press towards, where that really
-- | ends, what it leaves and the numbers that describe it.
type Choice = { want :: { x :: Int, r :: Int }, at :: { x :: Int, r :: Int }, after :: After, numbers :: Array Number }

-- | Every place the pair can get to from where it is, each once.
choices :: Sight -> Hand -> Pair -> Array Choice
choices sight hand pr = map describe (foldl reach [] targets)
  where
  board = fromCells sight.cells
  h = heightsOf board
  v = rivalOf sight.minChain sight.rival
  reach acc t =
    let
      m = drive h hand t.x t.r
    in
      if foldl (\seen p -> seen || (p.at.x == m.x && p.at.r == m.r)) false acc then acc else snoc acc { want: t, at: m }
  describe p =
    let
      a = landing sight board sight.pending sight.carry pr p.at.x p.at.r
    in
      { want: p.want, at: p.at, after: a, numbers: numbers sight v a }

-- | The turn and column to press towards for pair `pr` (`nx` follows), from where it is.
-- | Nothing when every place loses.
plan :: Judge -> Sight -> Hand -> Pair -> Pair -> Int -> Maybe { x :: Int, r :: Int }
plan judge sight hand pr nx seed =
  let
    v = rivalOf sight.minChain sight.rival
    rate acc c =
      let
        Tuple s' n = nextRand acc.seed
        r = if c.after.lost then losing else judge.rate c.numbers + (n - 0.5) * judge.noise
      in
        { seed: s', rated: snoc acc.rated { c, v: r } }
    rated = sortBy (comparing (negate <<< _.v)) (foldl rate { seed, rated: [] } (choices sight hand pr)).rated
    ahead p =
      if p.v <= losing then p
      else
        let
          x = afterNext judge sight v p.c.after nx
        in
          p { v = if x <= losing then p.v - 100.0 else (1.0 - judge.mix) * p.v + judge.mix * x }
    better best p = if maybe true (\b -> p.v > b.v) best then Just p else best
    choice = if judge.deep > 0 then foldl better Nothing (map ahead (take judge.deep rated)) else rated !! 0
  in
    choice >>= \p -> if p.v <= losing then Nothing else Just p.c.want

-- ---- the two ways of rating a place ----

-- | The network's sizes: `nNumbers` in, two layers, one number out.
hidden1 :: Int
hidden1 = 64

hidden2 :: Int
hidden2 = 32

-- | Element `i`, which the caller knows to be there: the loops below run thousands of times
-- | for one choice.
at :: Array Number -> Int -> Number
at xs i = unsafePartial (unsafeIndex xs i)

-- | `acc` plus `xs[from + k * step] * ys[k]` for every `k` below `n`.
dot :: Array Number -> Int -> Int -> Array Number -> Int -> Int -> Number -> Number
dot xs from step ys n k acc =
  if k >= n then acc else dot xs from step ys n (k + 1) (acc + at xs (from + k * step) * at ys k)

-- | The log odds of winning from a place, by the network with weights `w`.
netRate :: Array Number -> Array Number -> Number
netRate w = layers w hidden1 hidden2

-- | The weighted sum of the numbers.
linearRate :: Array Number -> Array Number -> Number
linearRate w f = dot w 0 1 f nNumbers 0 0.0
