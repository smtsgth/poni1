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
  ( Sight, Watched, Hand, Judge, Choice, After, Bits, Plane, choices, plan, netRate, linearRate
  ) where

import Prelude

import Data.Array (any, concatMap, filter, find, foldl, length, range, snoc, take, (!!))
import Data.Int (toNumber)
import Data.Int.Bits (complement, shl, zshr, (.&.), (.|.))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (sqrt)
import Data.Ord (abs)
import Data.Tuple (Tuple(..))
import FFI.Loops (layers)
import Jelly.Config (chainBonus, chainBonusMax, colourBonus, colourBonusMax, fallFrames, garbageDropMax, groupBonusMax, groupSize, lostWorth, maxPresses, maxTries, noWayOutCost, pointsPerGarbage, pointsPerJelly, popFrames, rainOrder, tacticScales, tacticUnits)
import Jelly.Core (Pair, bestBy, bestFirst, cols, dxOf, dyOf, garb, nColors, nextRand, rows, spawnX, spawnY, sure, turnTowards, turned, turns, visibleRows)

-- ---- planes of cells ----

-- | A set of cells. Column x is the lower or upper half of `a` (x = 0, 1), `b` or `c`; bit h
-- | of a half is the cell h rows above the floor, bit 12 the hidden row.
type Plane = { a :: Int, b :: Int, c :: Int }

-- | The cells of each colour and of garbage.
type Bits = { p0 :: Plane, p1 :: Plane, p2 :: Plane, p3 :: Plane, gp :: Plane }

-- | No cell at all.
none :: Plane
none = { a: 0, b: 0, c: 0 }

-- | The bits of rows 0 to 12 of both halves, and of the visible rows 0 to 11.
allRows :: Int
allRows = 0x1FFF1FFF

-- | The rows that the player sees: only there do jellies pop.
visibleBits :: Plane
visibleBits = { a: 0x0FFF0FFF, b: 0x0FFF0FFF, c: 0x0FFF0FFF }

-- | The cells that are in either set.
orP :: Plane -> Plane -> Plane
orP m n = { a: m.a .|. n.a, b: m.b .|. n.b, c: m.c .|. n.c }

-- | The cells that are in both.
andP :: Plane -> Plane -> Plane
andP m n = { a: m.a .&. n.a, b: m.b .&. n.b, c: m.c .&. n.c }

-- | The cells of `m` that are not in `n`.
without :: Plane -> Plane -> Plane
without m n = { a: m.a .&. complement n.a, b: m.b .&. complement n.b, c: m.c .&. complement n.c }

-- | Every cell moved up a row (out of the top they are lost).
upP :: Plane -> Plane
upP m = { a: (m.a `shl` 1) .&. allRows, b: (m.b `shl` 1) .&. allRows, c: (m.c `shl` 1) .&. allRows }

-- | Every cell moved down a row.
downP :: Plane -> Plane
downP m = { a: (m.a `zshr` 1) .&. allRows, b: (m.b `zshr` 1) .&. allRows, c: (m.c `zshr` 1) .&. allRows }

-- | Every cell moved a column to the right: from the lower half to the upper, and on into the
-- | next number.
rightP :: Plane -> Plane
rightP m = { a: m.a `shl` 16, b: (m.b `shl` 16) .|. (m.a `zshr` 16), c: (m.c `shl` 16) .|. (m.b `zshr` 16) }

-- | Every cell moved a column to the left.
leftP :: Plane -> Plane
leftP m = { a: (m.a `zshr` 16) .|. (m.b `shl` 16), b: (m.b `zshr` 16) .|. (m.c `shl` 16), c: m.c `zshr` 16 }

-- | Whether there is no cell in a set.
empty :: Plane -> Boolean
empty m = (m.a .|. m.b .|. m.c) == 0

-- | Whether two sets have the same cells.
samePlane :: Plane -> Plane -> Boolean
samePlane m n = m.a == n.a && m.b == n.b && m.c == n.c

-- | How many bits of a number are set, by adding up ever wider fields of it at once.
bitsIn :: Int -> Int
bitsIn v =
  let
    x = v - ((v `zshr` 1) .&. 0x55555555)
    y = (x .&. 0x33333333) + ((x `zshr` 2) .&. 0x33333333)
    z = (y + (y `zshr` 4)) .&. 0x0F0F0F0F
    w = z + (z `zshr` 8)
  in
    (w + (w `zshr` 16)) .&. 0x3F

-- | How many cells are in a set.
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

-- | Those `k` cells.
runP :: Int -> Int -> Int -> Plane
runP x h k = column x (((1 `shl` k) - 1) `shl` h)

-- | The lowest set bit of a plane, alone.
lowest :: Plane -> Plane
lowest m
  | m.a /= 0 = { a: m.a .&. negate m.a, b: 0, c: 0 }
  | m.b /= 0 = { a: 0, b: m.b .&. negate m.b, c: 0 }
  | otherwise = { a: 0, b: 0, c: m.c .&. negate m.c }

-- | The cells of colour `c` (0 to 3).
colour :: Bits -> Int -> Plane
colour b = case _ of
  0 -> b.p0
  1 -> b.p1
  2 -> b.p2
  _ -> b.p3

-- | Put more cells of a colour on a board.
addColour :: Bits -> Int -> Plane -> Bits
addColour b c m = case c of
  0 -> b { p0 = orP b.p0 m }
  1 -> b { p1 = orP b.p1 m }
  2 -> b { p2 = orP b.p2 m }
  _ -> b { p3 = orP b.p3 m }

-- | Every cell that holds something.
occupied :: Bits -> Plane
occupied b = orP (orP (orP b.p0 b.p1) (orP b.p2 b.p3)) b.gp

-- | Whether the cell where pairs come in is taken, which loses the game.
entryBlocked :: Bits -> Boolean
entryBlocked b = not (empty (andP (occupied b) (cellP spawnX (rows - 1 - spawnY))))

-- | The first of the two columns that share a word.
low :: Int -> Int
low word = word .&. 0xFFFF

-- | The second of them.
high :: Int -> Int
high word = word `zshr` 16

-- | How high each column stands.
heightsOf :: Bits -> Array Int
heightsOf b = map bitsIn [ low o.a, high o.a, low o.b, high o.b, low o.c, high o.c ]
  where
  o = occupied b

-- | The height of column `x`, from a list of the six.
at6 :: Array Int -> Int -> Int
at6 h x = fromMaybe 0 (h !! x)

-- | The cells of a grid, stacked in their columns (empty ones are skipped, so cells that
-- | are about to go can be left out and the rest still fall into place).
fromCells :: Array Int -> Bits
fromCells g = foldl stack { p0: none, p1: none, p2: none, p3: none, gp: none } (range 0 (cols - 1))
  where
  stack b x = go b x (rows - 1) 0
  -- up the column from the bottom row; `h` is how many cells it holds by now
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
    -- the cells that have a neighbour of their colour below, above and to either side
    u = andP m (upP m)
    d = andP m (downP m)
    l = andP m (leftP m)
    r = andP m (rightP m)
    -- those with both of two, or one of two
    ud = andP u d
    lr = andP l r
    uod = orP u d
    lor = orP l r
    -- those with three neighbours at least, and those with two at least
    three = orP (andP ud lor) (andP lr uod)
    two = orP (orP ud lr) (andP uod lor)
    -- where such a group must have a cell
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

-- | The bonus of one group for its size, as in `Jelly.Core.clearScore`.
sizeBonus :: Int -> Int
sizeBonus s = if s > groupSize then min groupBonusMax (s - (groupSize - 1)) else 0

-- | A column without the cells of `gone`, those above them moved down.
squeeze :: Int -> Int -> Int
squeeze v gone =
  if gone == 0 then v
  else
    let
      -- the lowest cell to go: what is under it stays, what is over it comes down by one
      first = gone .&. negate gone
      under = first - 1
    in
      squeeze ((v .&. under) .|. ((v `zshr` 1) .&. complement under)) ((gone .&. complement first) `zshr` 1)

-- | The same for all six columns.
squeezeP :: Plane -> Plane -> Plane
squeezeP m gone = { a: both m.a gone.a, b: both m.b gone.b, c: both m.c gone.c }
  where
  both v g = squeeze (low v) (low g) .|. (squeeze (high v) (high g) `shl` 16)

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
        -- every bit below the highest one that stays, by doubling: 1, 2, 4, 8 at a time
        s1 = kept .|. (kept `zshr` 1)
        s2 = s1 .|. (s1 `zshr` 2)
        s3 = s2 .|. (s2 `zshr` 4)
        s4 = s3 .|. (s3 `zshr` 8)
      in
        bitsIn (gone .&. (s4 `zshr` 1))

-- | A link of a chain: what is left, what it scored, and how long it takes on screen.
type Link = { board :: Bits, points :: Int, extra :: Int, frames :: Int }

-- | One link, after `done` of them: every group of four or more goes (or only those of
-- | colour `only`, when it is one), with the garbage beside them. Nothing when none goes.
popLink :: Bits -> Int -> Int -> Maybe Link
popLink b only done =
  let
    -- the jellies of each colour that go; `only` is the colour to look at, the others cannot have
    -- changed (-1: look at all)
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
        -- count them up: jellies, colours, groups and the groups' bonuses. Fewer than two groups' worth
        -- must be one group, so they need not be told apart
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
        -- garbage beside them goes too
        out = orP gone (andP (andP (around gone) b.gp) visibleBits)
        occ = occupied b
        -- the longest way any jelly falls says how long settling takes
        fall m n = max (dropOf (low m) (low n)) (dropOf (high m) (high n))
        far = max (fall occ.a out.a) (max (fall occ.b out.b) (fall occ.c out.c))
      in
        Just
          { board: { p0: squeezeP b.p0 out, p1: squeezeP b.p1 out, p2: squeezeP b.p2 out, p3: squeezeP b.p3 out, gp: squeezeP b.gp out }
          , points: pointsPerJelly * t.n * max 1 bonus
          , extra: t.groups - 1
          , frames: popFrames + fromMaybe popFrames (fallFrames !! far)
          }

-- | What a chain comes to: the board left, its links (those already done counted in), points,
-- | groups beyond one in a link, and frames.
type Chain = { board :: Bits, chain :: Int, points :: Int, extra :: Int, frames :: Int }

-- | Pop until nothing more goes, after `done` links. The first link may be of colour `only`.
runChain :: Bits -> Int -> Int -> Chain
runChain b0 only0 done = go { board: b0, chain: done, points: 0, extra: 0, frames: 0 } only0
  where
  go acc only = case popLink acc.board only acc.chain of
    Nothing -> acc
    Just l -> go
      { board: l.board, chain: acc.chain + 1, points: acc.points + l.points, extra: acc.extra + l.extra, frames: acc.frames + l.frames }
      (-1)

-- ---- what a board offers ----

-- | A chain that `k` jellies of one colour on one column would set off: the garbage it is
-- | worth, its links, the groups beyond one in them, and the board left.
type Trigger = { g :: Number, l :: Int, x :: Int, k :: Int, after :: Bits }

-- | Points as garbage jellies, with fractions.
garbageOf :: Int -> Number
garbageOf points = toNumber points / toNumber pointsPerGarbage

-- | Every column and colour where one to `most` jellies set something off (the fewest that do).
triggers :: Bits -> Array Int -> Int -> Int -> Array Trigger
triggers b h most minChain = concatMap onColumn (range 0 (cols - 1))
  where
  -- (a full column takes no jelly)
  onColumn x = let top = at6 h x in if top > rows - 2 then [] else concatMap (one x top) (range 0 (nColors - 1))
  one x top c =
    let
      m = andP (colour b c) visibleBits
      -- add one more jelly at a time until they join enough of their colour above or beside; the
      -- fewest that do it are what counts
      go k
        | k > most || top + k > rows - 1 = []
        | otherwise =
            let
              new = runP x top k
            in
              if empty (andP (around new) m) || countP (flood new (orP m new)) < groupSize then go (k + 1)
              else
                let
                  -- set it off, and see what it comes to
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

-- | What is seen on a board. Its shape: the heights `h`, the tallest and all together, garbage
-- | in sight, same-colour neighbours sideways and upwards, groups of two and three. Its chains,
-- | by what would set them off: `g1`, `g2`, `g3` are the most garbage that one, up to two and up
-- | to three jellies of one colour are worth, `l1` to `l3` the links of those and `x1`, `x2`
-- | their groups beyond one; `ways` counts the single jellies that set off more than one link.
-- | `restG` and `restL` are what up to two more jellies could do once the attack of `g2` is
-- | spent. `subG` and `subL` are a small attack with a single jelly, `keepG` what stays ready
-- | after it.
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
          if any (\seen -> seen.g == t.g && samePlane seen.o o) acc.seen then acc
          else
            let
              keep = maybe 0.0 _.g (bestOf 2 (triggers t.after (heightsOf t.after) 2 minChain))
              acc1 = acc { seen = snoc acc.seen { g: t.g, o } }
            in
              if keep > acc.keep || (keep == acc.keep && t.g > acc.g) then acc1 { g = t.g, keep = keep, l = t.l } else acc1
    shape = shapeOf b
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

-- | How the colours lie: same-colour neighbours sideways and upwards, groups of two and three.
shapeOf :: Bits -> { horiz :: Int, vert :: Int, twos :: Int, threes :: Int }
shapeOf b = foldl add { horiz: 0, vert: 0, twos: 0, threes: 0 } (range 0 (nColors - 1))
  where
  add acc c =
    let
      m = andP (colour b c) visibleBits
    in
      sizes (acc { horiz = acc.horiz + countP (andP m (rightP m)), vert = acc.vert + countP (andP m (upP m)) }) m
  -- one group after another
  sizes acc left
    | empty left = acc
    | otherwise =
        let
          g = flood (lowest left) left
          counted = case countP g of
            2 -> acc { twos = acc.twos + 1 }
            3 -> acc { threes = acc.threes + 1 }
            _ -> acc
        in
          sizes counted (without left g)

-- ---- the other board ----

-- | What is seen of the other board: its cells (those popping left out), whether it is
-- | settling after a pair, the links so far, garbage waiting for it, its score not yet
-- | turned into garbage, and the frames until its next link.
type Watched = { cells :: Array Int, settling :: Boolean, chain :: Int, pending :: Int, carry :: Int, frames :: Int }

-- | The other board as it will be when its chain has run out: what is seen on it, the garbage
-- | that will come from it, the garbage it has waiting itself, and the frames until then.
type Rival = { eyes :: Eyes, incoming :: Int, pend :: Int, frames :: Int }

-- | The other board with its running chain seen to the end.
rivalOf :: Int -> Maybe Watched -> Rival
rivalOf minChain = case _ of
  Nothing -> { eyes: look (fromCells []) minChain, incoming: 0, pend: 0, frames: 0 }
  Just w ->
    let
      -- while it settles or pops the chain is run to its end; if its pair is still falling, what lies
      -- there is what there is
      b = fromCells w.cells
      r = if w.settling then runChain b (-1) w.chain else { board: b, chain: w.chain, points: 0, extra: 0, frames: 0 }
      future = if r.points > 0 then (r.points + w.carry) / pointsPerGarbage else 0
    in
      -- what it earns first cancels what is waiting for it, and only the rest comes over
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
    -- the board with the pair set down; upright, one jelly lies on the other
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
    -- garbage first cancels what is announced; the rest is sent, if the chain is long enough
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
    , lost: entryBlocked c.board
    }

-- | Garbage on a scale where the first pieces count most: the square root, 1 for 36 of them and
-- | at most 2.
sg :: Number -> Number
sg g = sqrt (min g tacticScales.attackMost) / tacticScales.attack

-- | The numbers for the board `a` leaves, in the order the network learnt them.
numbers :: Sight -> Rival -> After -> Array Number
numbers sight v a =
  let
    e = look a.board sight.minChain
    o = v.eyes
    n = toNumber
    by = tacticScales
    -- heights against the visible board, and its cells
    tallest = n visibleRows
    cells = n (visibleRows * cols)
    h x = n (at6 e.h x) / tallest
    h2 = at6 e.h spawnX
    oh2 = at6 o.h spawnX
    coming = n (a.pend + v.incoming)
    room = max 1.0 (n ((visibleRows - h2) * cols - 2))
    opend = n (v.pend + a.attack)
    oroom = max 1.0 (n ((visibleRows - oh2) * cols - 2))
    atk = sg (n a.attack)
    og = sg o.g2
    uneven = foldl (\s x -> s + abs (at6 e.h x - at6 e.h (x + 1))) 0 (range 0 (cols - 2))
    flag p = if p then 1.0 else 0.0
  in
    -- what one, two and three more jellies would set off on one's own board
    [ sg e.g1, sg e.g2, sg e.g3, n e.l1 / by.links, n e.l2 / by.links, n e.l3 / by.links, n e.x1 / by.extra, n e.x2 / by.extra
    -- what is left after that attack, and the small attacks beside it
    , sg e.restG, n e.restL / by.restLinks, sg e.subG, sg e.keepG, n e.subL / by.smallLinks, n e.ways / by.ways
    -- the heights, and how near the middle is to the top
    , h 0, h 1, h 2, h 3, h 4, h 5, flag (h2 >= by.high), flag (h2 >= by.higher), h spawnX * h spawnX
    -- the shape of the board, and how the colours lie
    , n e.maxh / tallest, n e.total / cells, n e.gar / by.garbage, n e.horiz / by.touching, n e.vert / by.touching, n e.twos / by.twos, n e.threes / by.threes, n uneven / by.uneven
    -- what this very placement does: garbage sent and cancelled, its links and frames
    , atk, n a.off / by.cancelled, n a.chain / by.links, n a.frames / by.frames
    -- the garbage to come: whether there is room for it, and whether it can be answered
    , n a.pend / by.garbage, min by.fullest (coming / room), flag (coming > 0.0 && e.g1 >= coming), flag (coming > 0.0 && e.g2 >= coming)
    -- the rival's running chain
    , sg (n v.incoming), if v.incoming > 0 then n v.frames / by.frames else 0.0
    -- the rival's board: its chains, then its shape
    , sg o.g1, sg o.g2, sg o.g3, n o.l2 / by.links, sg o.restG, n o.ways / by.ways
    , n oh2 / tallest, n o.maxh / tallest, n o.total / cells, n o.gar / by.garbage, (n oh2 / tallest) * (n oh2 / tallest)
    -- the garbage waiting there against the room left, and who has the bigger chain ready
    , opend / by.garbage, min by.fullest (opend / oroom), og - sg e.g2
    -- products, which the plain weights could not make by themselves: an attack counts more
    -- against a high board, or against one with much to lose
    , atk * (n oh2 / tallest) * (n oh2 / tallest) * by.highRival, atk * og, sg e.g1 * og, sg e.g2 * og, sg e.g2 * sg (n v.incoming), sg e.subG * og
    -- whether it loses, and a constant
    , flag a.lost, 1.0
    ]

-- ---- getting there ----

-- | Whether a pair with its pivot at x, y turned r would be free, over columns of these heights.
fitsAt :: Array Int -> Int -> Int -> Int -> Boolean
fitsAt h x y r = open x y && open (x + dxOf r) (y + dyOf r)
  where
  open cx cy = cx >= 0 && cx < cols && cy < rows && (cy < 0 || cy < rows - at6 h cx)

-- | Where the pair really drops when the CPU presses its keys for column x turned r: turns
-- | first, as the game turns them (`Jelly.Core.turned`), then sideways.
drive :: Array Int -> Hand -> Int -> Int -> { x :: Int, r :: Int }
drive h hand wx wr = turn hand
  where
  turn s
    | s.r /= wr && s.tries < maxTries && s.presses < maxPresses =
        -- the first place the game would try that is free; if none is, the key was pressed in vain
        case find (\p -> p.y >= 0 && fitsAt h p.x p.y p.r) (turned (turnTowards wr s.r) s) of
          Just p -> turn p { presses = s.presses + 1 }
          Nothing -> turn s { tries = s.tries + 1, presses = s.presses + 1 }
    | otherwise = move s
  -- one column at a time, until something is in the way
  move s
    | s.x /= wx && s.tries < maxTries && s.presses < maxPresses =
        let
          d = if wx > s.x then 1 else -1
        in
          if fitsAt h (s.x + d) s.y s.r then move s { x = s.x + d, presses = s.presses + 1 }
          else { x: s.x, r: s.r }
    | otherwise = { x: s.x, r: s.r }

-- | Every turn and column, in the game's order.
targets :: Array { x :: Int, r :: Int }
targets = concatMap (\r -> map (\x -> { x, r }) (filter (\x -> x + dxOf r >= 0 && x + dxOf r < cols) (range 0 (cols - 1)))) (range 0 (turns - 1))

-- ---- choosing ----

-- | How to judge: the rating of a place's numbers, how many of the best places are looked
-- | into with the next pair (0 = none) and how much that counts, and the noise added.
type Judge = { rate :: Array Number -> Number, deep :: Int, mix :: Number, noise :: Number }

-- | What the next pair could make of a board (after the garbage waiting has come down).
afterNext :: Judge -> Sight -> Rival -> After -> Pair -> Number
afterNext judge sight v0 a nx =
  let
    -- the attack of this placement is on its way to the rival by then
    v = v0 { pend = v0.pend + a.attack }
    -- the garbage waiting comes down first, as much as falls at one time
    n = min garbageDropMax a.pend
    dropped = if a.pend > 0 then rain n a.board else a.board
    pend = if a.pend > 0 then a.pend - n else a.pend
    h = heightsOf dropped
    -- the best place for the next pair, which starts from where pairs come in
    step best t =
      let
        m = drive h { x: spawnX, y: spawnY, r: 0, tries: 0, presses: 0 } t.x t.r
        after = landing sight dropped pend a.carry nx m.x m.r
      in
        if after.lost then best else max best (judge.rate (numbers sight v after))
  in
    if a.pend > 0 && entryBlocked dropped then lostWorth
    else foldl step lostWorth targets

-- | Garbage as it would come down, the odd ones left in a fixed order of columns.
rain :: Int -> Bits -> Bits
rain n b = foldl pour b (range 0 (cols - 1))
  where
  h = heightsOf b
  pour acc i =
    let
      x = fromMaybe 0 (rainOrder !! i)
      -- an even share for each column, and one more for the first few in that order
      k = n / cols + (if i < n `mod` cols then 1 else 0)
      top = at6 h x
      -- (what does not fit is left out)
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
  -- different keys can end in the same place when something is in the way: keep the first
  reach acc t =
    let
      m = drive h hand t.x t.r
    in
      if any (\p -> p.at.x == m.x && p.at.r == m.r) acc then acc else snoc acc { want: t, at: m }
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
    -- every place by the numbers that describe it, with noise for the weaker CPUs
    rate acc c =
      let
        Tuple s' n = nextRand acc.seed
        r = if c.after.lost then lostWorth else judge.rate c.numbers + (n - 0.5) * judge.noise
      in
        { seed: s', rated: snoc acc.rated { c, v: r } }
    rated = bestFirst _.v (foldl rate { seed, rated: [] } (choices sight hand pr)).rated
    -- the best of them again, with what the next pair could do from there; if every place of that
    -- one loses, this place is worth much less
    ahead p =
      if p.v <= lostWorth then p
      else
        let
          x = afterNext judge sight v p.c.after nx
        in
          p { v = if x <= lostWorth then p.v - noWayOutCost else (1.0 - judge.mix) * p.v + judge.mix * x }
    choice = if judge.deep > 0 then bestBy _.v (map ahead (take judge.deep rated)) else rated !! 0
  in
    -- nothing, if even the best loses
    choice >>= \p -> if p.v <= lostWorth then Nothing else Just p.c.want

-- ---- the two ways of rating a place ----

-- | `acc` plus `xs[from + k * step] * ys[k]` for every `k` below `n`.
dot :: Array Number -> Int -> Int -> Array Number -> Int -> Int -> Number -> Number
dot xs from step ys n k acc =
  if k >= n then acc else dot xs from step ys n (k + 1) (acc + sure xs (from + k * step) * sure ys k)

-- | The log odds of winning from a place, by the network with weights `w`.
netRate :: Array Number -> Array Number -> Number
netRate w = layers tacticUnits.leak w tacticUnits.first tacticUnits.second

-- | The weighted sum of the numbers.
linearRate :: Array Number -> Array Number -> Number
linearRate w f = dot w 0 1 f nNumbers 0 0.0
