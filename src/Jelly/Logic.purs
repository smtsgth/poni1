-- | Pure game rules for one board, including how the falling pair moves.
-- |
-- | ## The life of a board (`Board.phase`)
-- |
-- |   Idle --spawn--> Fall --lock--> Settle --(cells landed)--> checkClear
-- |     checkClear: groups of `groupSize`+ found -> Pop --(env.pop ms)--> finishPop --> Settle (again)
-- |                 none left, garbage waiting -> dropGarbage --> Settle
-- |                 none left, none waiting -> spawn the next pair (chain ends)
-- |   Dead: the spawn point was blocked (`lose`).
-- |
-- | Each Settle->Pop->Settle round is one more link of a chain (`Board.chain`).
-- | Nothing here touches the screen or the clock: `update` takes the elapsed time and
-- | gives back the new board plus events (`Ev`) for sound, learning and so on.
-- | The grid is a flat array of `Maybe Cell`, indexed with `ix x y`; `Cell.oy` is how far
-- | (in rows) a cell is still above its place, so a negative value means "falling".
module Jelly.Logic
  ( Env
  , Ev(..)
  , Thought
  , Action(..)
  , Step
  , newBoard
  , resetBoard
  , input
  , update
  , pairAt
  , rivalsOf, targetOf, send
  , lock
  , childOf, ghostCells, inDanger, fallOffset
  ) where

import Prelude

import Data.Array (any, concat, elem, filter, find, foldl, head, length, mapMaybe, mapWithIndex, null, replicate, slice, snoc, sortBy, take, (!!), (..))
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Tuple (Tuple(..), fst, snd)
import Jelly.AI (Brain, rewardOf)
import Jelly.AI as AI
import Jelly.Config (Traits, deathReward, dropAtOnce, fallAccel, fallMs, garbageDropMax, garbageJitter, hardDropPoints, levelEveryMs, levelEveryPoints, lockMs, lockResets, lookAheadWaitMs, maxSpeedLevel, maxTries, neuralLevel, noMinChain, pairLevelStepMs, pairMinMs, pairStartMs, pressDown, readsFar, softDropMs, softDropPoints, softLockMs, squashMs, strongLevel, thinkDeep, thinkLight, deepDepth, deepWaitMs, usualAim)
import Jelly.Core (AiPlan, Board, Cell, Experience, Grid, Pair, Phase(..), Piece, allCells, bigOnes, byColumns, cellAt, cellIx, changeAt, clearScore, clearedBy, colOf, colorAt, cols, dxOf, dyOf, emptyGrid, garb, garbageFor, groupsOf, ix, newCell, nextRand, randoms, rowOf, rows, setAt, spawnX, spawnY, toI, turnTowards, turned)
import Jelly.Effects (ageParticles, ageTexts, chainText, sparks)
import Jelly.Tactics as Tactics

-- | What a board needs to know about the game around it.
type Env =
  { pairs :: Array Pair -- the board's queue
  , players :: Int
  , elapsed :: Number -- ms since the game began
  , brain :: Maybe Brain -- the neural CPU's network, if there is one
  , styles :: Array Traits -- how the hand-made CPUs play, in the order of their levels
  , quick :: Boolean -- CPUs act without any delay
  , grid :: Boolean -- dots on the board
  , pop :: Number -- ms a cleared jelly takes to vanish
  , drop :: Number -- ms a jelly takes to fall one row
  , wait :: Number -- extra ms a CPU waits before moving
  , ask :: Boolean -- looking further ahead is left to others (see `decide`)
  , minChain :: Int -- the shortest chain that sends garbage (連鎖縛り; 1 = every chain does)
  , alarm :: Int -- announced garbage that makes a CPU that holds chains back pop what it can (`heed`)
  , style :: Int -- what the tactics CPU plays for: 0, the win, to `styleSteps`, long chains
  , rivals :: Array Board -- the other boards still playing, which the tactics look at
  }

-- | A neural CPU's thinking that is done apart from the game (see `Env.ask`): the board
-- | it is for, its placement counter, the grid, the pair to place, the next pair and the seed.
type Thought = { idx :: Int, qi :: Int, lv :: Int, grid :: Array Int, cur :: Piece, nx :: Pair, coming :: Array Pair, deep :: Boolean, seed :: Int }

-- | What happened on a board in one step: a CPU asks for its look-ahead (`EvThink`), the pair
-- | moved, turned or locked (where), a pop (jellies, groups), a link of a chain (its number),
-- | garbage came down, the board is lost, garbage is sent (how much), and a lesson for the
-- | neural CPU.
data Ev = EvThink Thought | EvMove | EvRotate | EvLock Piece | EvPop Int Int | EvChain Int | EvGarbage | EvLose | EvAttack Int | EvLearn Experience

-- | What a key does to the pair: a step left or right, falling faster, a turn either way,
-- | dropping at once.
data Action = ALeft | ARight | ADown | ARotR | ARotL | AHard

derive instance eqAction :: Eq Action

-- | The result of advancing a board: the new board and what happened (for sound, effects,
-- | and learning); the caller must handle the events.
type Step = { b :: Board, evs :: Array Ev }

-- | Offsets that keep the random draws for garbage and sparks apart from the board's
-- | other draws.
garbageSalt :: Int
garbageSalt = 7

-- | The same for the lights of a pop, times the cell's number, so that no two jellies throw the
-- | same ones.
sparkSalt :: Int
sparkSalt = 97

-- | A rival not chosen yet (see `Board.target`).
noTarget :: Int
noTarget = -1

-- | A step with no events.
quiet :: Board -> Step
quiet b = { b, evs: [] }

-- | The `i`th pair of the queue.
pairAt :: forall r. { pairs :: Array Pair | r } -> Int -> Pair
pairAt env i = fromMaybe { a: 0, b: 0 } (env.pairs !! i)

-- | An empty board that waits for its first pair. `cpu` is the level that plays it (Nothing: a
-- | person) and `seed` starts its random numbers.
newBoard :: Int -> Maybe Int -> Int -> Board
newBoard idx cpu seed =
  { idx, cpu, grid: emptyGrid, cur: Nothing, phase: Idle, qi: 0, score: 0, chain: 0, maxChain: 0
  , acc: 0.0, lockT: 0.0, lockMoves: 0, soft: false, popT: 0.0, pending: 0, carry: 0, held: 0
  , garbDone: false, alive: true, target: noTarget, parts: [], texts: [], ai: Nothing, aim: Nothing, seed
  }

-- | Empty a board and bring in its first pair, which starts the game on it.
resetBoard :: Env -> Board -> Step
resetBoard env b = spawn env (newBoard b.idx b.cpu b.seed)

-- | How far the pair is between its row and the next one (0 to 1), for drawing it smoothly.
fallOffset :: Env -> Board -> Number
fallOffset env b = if grounded b then 0.0 else min 1.0 (b.acc / speed env b)

-- | Bring in the next pair at the spawn point (`spawnX`, `spawnY`), or lose if that spot is
-- | taken. A CPU also decides here where to put the pair (`AI.plan`); the neural CPU may
-- | first take a quick plan and ask for a better one (`EvThink`, see `Env.ask`).
spawn :: Env -> Board -> Step
spawn env b =
  let
    p = pairAt env b.qi
    piece = { x: spawnX, y: spawnY, r: 0, a: p.a, b: p.b }
    -- a chain that stopped short of 連鎖縛り leaves nothing to send
    b1 = b { qi = b.qi + 1, cur = Just piece, acc = 0.0, lockT = 0.0, lockMoves = 0, garbDone = false, chain = 0, soft = false, held = 0 }
  in
    if isJust (cellAt b.grid spawnX spawnY) then lose b1
    else
      let
        Tuple s' _ = nextRand b1.seed
        cpu = decide env b1 piece
        feat = cpu.ai >>= \a -> if null a.feat then Nothing else Just a.feat
      in
        { b: b1 { phase = Fall, ai = cpu.ai, seed = s', aim = map { feat: _, score: b.score } feat }
        , evs: lesson b 0.0 feat <> cpu.asks
        }

-- | Where a CPU wants to put the pair it has just got (nothing for a person). With `env.ask`,
-- | one that looks further ahead first takes a quick choice, and the looking ahead is left to
-- | whoever handles the `EvThink` it asks with.
decide :: Env -> Board -> Piece -> { ai :: Maybe AiPlan, asks :: Array Ev }
decide env b piece = case b.cpu of
  Nothing -> { ai: Nothing, asks: [] }
  Just lv ->
    let
      tr = AI.traits env.styles lv
      nx = pairAt env b.qi
      -- (the search of the pairs to come does not know of garbage: with it announced, think as usual)
      deep = lv == neuralLevel && maybe false (\br -> br.think == thinkDeep) env.brain && b.pending < env.alarm
      coming = slice (b.qi + 1) (b.qi + if deep then deepDepth - 1 else 3) env.pairs
      planned quick = hold (env.ask && ahead) deep (noWait env (heed env b lv (AI.plan quick lv b.grid piece nx coming b.seed)))
      neuralAhead = lv == neuralLevel && maybe false AI.looksAhead env.brain
      ahead = neuralAhead || (lv <= strongLevel && readsFar tr)
      asks = [ EvThink { idx: b.idx, qi: b.qi, lv, grid: toI b.grid, cur: piece, nx, coming, deep, seed: b.seed } ]
    in
      if AI.tactical env.styles lv then { ai: Just (noWait env (rethink env b lv (AI.goTo tr.delay { x: piece.x, r: piece.r } []))), asks: [] }
      else if not (env.ask && ahead) then { ai: Just (planned env), asks: [] }
      -- (reading far, the quick choice reads one pair)
      else if neuralAhead then { ai: Just (planned env { brain = map (_ { think = thinkLight }) env.brain }), asks }
      else { ai: Just (planned env { styles = map (\s -> s { depth = min 1 s.depth }) env.styles }), asks }

-- | With `env.alarm` garbage or more announced, a CPU that holds chains back pops with this
-- | pair if it can, however short the chain (`AI.counter`). Less than that it lets fall,
-- | rather than break up what it is building. The neural CPU holds chains back, and so does
-- | any CPU under 連鎖縛り or one that is set to go for chains longer than usual.
heed :: Env -> Board -> Int -> AiPlan -> AiPlan
heed env b lv p = case b.cur of
  -- the tactics weigh the announced garbage themselves: with more of it, they choose again
  _ | AI.tactical env.styles lv -> if b.pending > p.seen then rethink env b lv p else p
  Just c | b.pending >= env.alarm && holdsBack -> AI.counter b.grid c p
  _ -> p
  where
  tr = AI.traits env.styles lv
  holdsBack = lv == neuralLevel || env.minChain > noMinChain || tr.aim > usualAim || readsFar tr

-- | The tactics' plan for the pair in hand, from where it is (`p` is the plan so far).
rethink :: Env -> Board -> Int -> AiPlan -> AiPlan
rethink env b lv p = case b.cur of
  Nothing -> p
  Just c ->
    let
      hand = { x: c.x, y: c.y, r: c.r, tries: p.tries, presses: p.presses }
    in
      case AI.tacticPlan env lv (sightOf env b) hand { a: c.a, b: c.b } (pairAt env b.qi) b.seed of
        Just m -> p { x = m.x, r = m.r, seen = b.pending }
        Nothing -> p { seen = b.pending }

-- | The boards that board `i` can send garbage to.
rivalsOf :: Int -> Array Board -> Array Board
rivalsOf i = filter (\b -> b.idx /= i && b.alive)

-- | The board that garbage from board `i` goes to: while a chain lasts the one that its first link
-- | hit, if that is still in the game, and else one of the rivals, which `draw` picks by its place
-- | among so many. Nothing when no rival is left.
targetOf :: forall m. Applicative m => (Int -> m Int) -> Int -> Array Board -> m (Maybe Int)
targetOf draw i boards = case boards !! i >>= \me -> if me.chain > 1 then find (\b -> b.idx == me.target) rivals else Nothing of
  Just kept -> pure (Just kept.idx)
  Nothing
    | null rivals -> pure Nothing
    | otherwise -> draw (length rivals) <#> \k -> _.idx <$> rivals !! k
  where
  rivals = rivalsOf i boards

-- | Announce `n` garbage from one board to another, which is the first one's target from now on.
-- | (It falls when that board next has nothing to pop.)
send :: Int -> Int -> Int -> Array Board -> Array Board
send from to n = changeAt from (_ { target = to }) <<< changeAt to (\b -> b { pending = b.pending + n })

-- | What the tactics see: their own board, and the board of the rival they attack (or of
-- | any other one) with what is going on there. Jellies that are popping are left out.
sightOf :: Env -> Board -> Tactics.Sight
sightOf env b =
  { cells: toI b.grid
  , pending: b.pending
  , carry: b.carry
  , versus: env.players > 1
  , minChain: env.minChain
  -- the board it attacks, or the first one left if that has lost
  , rival: map watched (case find (\o -> o.idx == b.target) env.rivals of
      Just o -> Just o
      Nothing -> head env.rivals)
  }
  where
  watched o =
    -- what is popping is as good as gone
    { cells: map (maybe (-1) (\c -> if c.pop then -1 else c.c)) o.grid
    , settling: o.phase == Settle || o.phase == Pop
    , chain: o.chain
    , pending: o.pending
    , carry: o.carry
    -- how long its pop still takes, in frames
    , frames: if o.phase == Pop then floor (max 0.0 (env.pop - o.popT) / screenFrameMs) + 1 else 1
    }

-- | A frame of a screen at 60 a second, in ms: the unit the tactics count time in.
screenFrameMs :: Number
screenFrameMs = 1000.0 / 60.0

-- | While its look-ahead is out, a CPU waits (up to `lookAheadWaitMs`, or `deepWaitMs` for the
-- | longer search) for the answer.
hold :: Boolean -> Boolean -> AiPlan -> AiPlan
hold on deep a = if on then a { t = negate (if deep then deepWaitMs else lookAheadWaitMs) } else a

-- | With `quick`, a CPU starts moving the moment its pair appears; otherwise
-- | `env.wait` ms are added to its pause.
noWait :: Env -> AiPlan -> AiPlan
noWait env a = if env.quick then a { t = 0.0 } else a { t = a.t - env.wait }

-- | The board is out: the neural CPU is taught that its last move was fatal (`deathReward`).
lose :: Board -> Step
lose b =
  { b: b { alive = false, phase = Dead, cur = Nothing, ai = Nothing, aim = Nothing }
  , evs: lesson b deathReward Nothing <> [ EvLose ]
  }

-- | What the neural CPU learns from its last placement: the points it earned
-- | (plus `extra`), and the features of the position that followed, if any.
lesson :: Board -> Number -> Maybe (Array Number) -> Array Ev
lesson b extra next = case b.aim of
  Just m | isJust next || extra /= 0.0 -> [ EvLearn { feat: m.feat, reward: rewardOf (b.score - m.score) + extra, next } ]
  _ -> []

-- | Drop the pair straight down and lock it at once; `hardDropPoints` per row it fell.
hardDrop :: Board -> Step
hardDrop b = case b.cur of
  Just _ | b.phase == Fall -> go b 0
  _ -> quiet b
  where
  go bb n =
    if grounded bb then lock bb { score = bb.score + n * hardDropPoints }
    else go bb { cur = map lowered bb.cur } (n + 1)

-- | A key press for a board. `rep` is true for a key repeat (held down), which must not
-- | hard-drop again. Down only sets `soft`; `fallTick` then falls fast while it is held.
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
  -- what a move or turn came to; one that is not possible makes no sound either
  mv m ev = case m of
    Just b' -> { b: b', evs: [ ev ] }
    Nothing -> quiet b

-- | Fix the pair in the grid (a jelly above the top edge is dropped), start the squash
-- | animation (`sq`) and let everything fall to its place.
lock :: Board -> Step
lock b = case b.cur of
  Nothing -> quiet b
  Just c ->
    let
      Tuple cx cy = childOf c
      landed colour = (newCell colour) { sq = 1.0 }
      placed = setCell cx cy (landed c.b) (setCell c.x c.y (landed c.a) b.grid)
    in
      { b: b { grid = gravity placed, cur = Nothing, phase = Settle }, evs: [ EvLock c ] }

-- | Compact every column downward; moved cells get a negative offset so they animate falling.
gravity :: Grid -> Grid
gravity g = byColumns Nothing column
  where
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

-- | Clear any groups big enough to pop, or, when none are left, drop waiting garbage
-- | (once per turn) or bring in the next pair.
checkClear :: Env -> Board -> Step
checkClear env b = case bigOnes (groupsOf (toI b.grid)) of
  [] ->
    if b.pending > 0 && not b.garbDone then dropGarbage (b { garbDone = true, phase = Settle })
    else spawn env b
  gs -> popGroups env b gs

-- | Start popping the groups that are big enough: score them, count the chain,
-- | and send or cancel garbage with what they earn. Under 連鎖縛り (`env.minChain`) a
-- | chain shorter than that sends nothing: its garbage can still cancel what is coming,
-- | and the rest is held until a link reaches the number, which sends it all (it is lost
-- | if the chain stops first, see `spawn`).
popGroups :: Env -> Board -> Array (Array Int) -> Step
popGroups env b gs =
  let
    chain = b.chain + 1
    -- the points of this link, by its groups' sizes and colours
    gained = clearScore chain (map (\gp -> { size: length gp, color: fromMaybe 0 (map (colourIx b.grid) (gp !! 0)) }) gs)
    first = fromMaybe 0 (gs !! 0 >>= (_ !! 0))
    -- the cells that go, garbage beside the groups included
    cleared = clearedBy (colorAt b.grid) gs
    -- garbage earned first cancels garbage on its way here
    garbage = garbageFor (env.players > 1) (gained + b.carry)
    total = b.held + garbage.send
    -- `off` of it is cancelled, `att` goes out now, and the rest is held back
    off = min b.pending total
    att = if chain >= env.minChain then total - off else 0
    -- under 連鎖縛り the first link that can send picks its rival afresh, as the first
    -- link of a chain does without the rule
    target = if env.minChain > noMinChain && chain == env.minChain then noTarget else b.target
    b1 = b
      { grid = foldl markPop b.grid cleared
      , chain = chain, maxChain = max b.maxChain chain, score = b.score + gained
      -- (from the second link on, the word goes up from the first cell of the first group)
      , texts = if chain > 1 then snoc b.texts (chainText chain (colOf first) (rowOf first)) else b.texts
      , phase = Pop, popT = 0.0, carry = garbage.carry, pending = b.pending - off
      , held = total - off - att, target = target
      }
  in
    { b: b1, evs: [ EvPop (length cleared) (length gs), EvChain chain ] <> (if att > 0 then [ EvAttack att ] else []) }
  where
  markPop g i = case cellIx g i of
    Just c -> setAt i (Just c { pop = true }) g
    Nothing -> g

-- | Drop up to `garbageDropMax` waiting garbage jellies, spread evenly over the columns;
-- | the leftover few go to randomly chosen columns.
dropGarbage :: Board -> Step
dropGarbage b =
  let
    n = min b.pending garbageDropMax
    -- two random numbers for each column: one to draw lots with, one for how high it starts
    rs = randoms b.seed (cols + cols)
    r i = fromMaybe 0.0 (rs !! i)
    order = map fst (sortBy (comparing snd) (map (\x -> Tuple x (r x)) (0 .. (cols - 1))))
    -- the odd ones go to the columns drawn first
    extra = take (n `mod` cols) order
    count x = n / cols + (if elem x extra then 1 else 0)
    addCol g x =
      let
        -- stacked in their final places already, but shown above the board, from where they fall;
        -- each column starts a little higher or lower than its neighbours
        lowest = landRow g x
        jitter = r (cols + x) * garbageJitter
        add gg k = setCell x (lowest - k) (newCell garb) { oy = -(toNumber rows) - jitter } gg
      in
        -- a range never is empty (0 .. -1 is [0, -1]), so ask first
        if count x == 0 then g else foldl add g (0 .. (count x - 1))
    Tuple s' _ = nextRand (b.seed + garbageSalt)
  in
    { b: b { grid = foldl addCol b.grid (0 .. (cols - 1)), pending = b.pending - n, seed = s' }, evs: [ EvGarbage ] }

-- | Remove the popped jellies, leaving sparks, and let the rest fall.
finishPop :: Board -> Board
finishPop b =
  let
    popped = filter (\i -> maybe false _.pop (cellIx b.grid i)) allCells
    -- each jelly throws its own lights, by its place in the list
    spark k i = sparks (b.seed + k + i * sparkSalt) b.chain (colOf i) (rowOf i) (colourIx b.grid i)
    cleared = map (\m -> if maybe false _.pop m then Nothing else m) b.grid
  in
    b
      { grid = gravity cleared
      , parts = b.parts <> concat (mapWithIndex spark popped)
      , phase = Settle
      , seed = b.seed + length popped
      }

-- | Milliseconds the pair takes to fall one row: `pairStartMs` at the start and faster by
-- | the level, or `softDropMs` while the down key is held. The level goes up with time in
-- | battles and with points when playing alone.
speed :: Env -> Board -> Number
speed env b =
  if b.soft then softDropMs
  else
    let
      lvl = min maxSpeedLevel (if env.players > 1 then floor (env.elapsed / levelEveryMs) else b.score / levelEveryPoints)
    in
      max pairMinMs (pairStartMs - toNumber lvl * pairLevelStepMs)

-- | Advance one board by dt milliseconds. What happens depends on the phase: Fall moves
-- | the pair (and the CPU's keys), Settle lets cells land, then checks for groups, and Pop
-- | times the popping animation. Particles, texts and squash always age.
update :: Env -> Number -> Board -> Step
update env dt b0 =
  let
    -- lights, words and squashed jellies move on whatever the board is doing
    unsquash c = if c.sq > 0.0 then c { sq = max 0.0 (c.sq - dt / squashMs) } else c
    -- (most of the time nothing is squashed, and the grid stays as it is)
    squashed = any (maybe false (\c -> c.sq > 0.0)) b0.grid
    b = b0
      { parts = ageParticles dt b0.parts, texts = ageTexts dt b0.texts
      , grid = if squashed then map (map unsquash) b0.grid else b0.grid
      }
  in
    case b.phase of
      -- a pair is falling: a CPU acts first, and may have set it down by that
      Fall ->
        let
          st = if isJust b.cpu then think env dt b else quiet b
        in
          if st.b.phase /= Fall then st else appendEvs st.evs (fallTick env dt st.b)
      -- jellies fall into the gaps; once all have landed, see whether something pops
      Settle ->
        let
          b' = b { grid = map (map (fallCell env.drop dt)) b.grid }
        in
          if any (maybe false (\c -> c.oy < 0.0)) b'.grid then quiet b' else checkClear env b'
      -- the vanishing ones are shown until their time is over, then the rest falls
      Pop ->
        let
          b' = b { popT = b.popT + dt }
        in
          quiet (if b'.popT >= env.pop then finishPop b' else b')
      _ -> quiet b

-- | A jelly above its place falls faster and faster, and squashes when it lands.
-- | `ms` is how long one row takes to fall (`fallMs` is the original feel); 0 lands at once.
fallCell :: Number -> Number -> Cell -> Cell
fallCell ms dt c
  | c.oy >= 0.0 = c
  | ms <= 0.0 = c { oy = 0.0, vy = 0.0 }
  | otherwise =
      let
        k = fallMs / ms
        vy = c.vy + dt * fallAccel * k * k
        oy = c.oy + vy * dt
      in
        if oy >= 0.0 then c { oy = 0.0, vy = 0.0, sq = 1.0 } else c { oy = oy, vy = vy }

-- | Put earlier events in front of those of a step.
appendEvs :: Array Ev -> Step -> Step
appendEvs evs st = st { evs = evs <> st.evs }

-- | The pair falls one row per `speed` ms. Once it rests on something, it locks after
-- | `lockMs` (`softLockMs` with soft drop); each move or turn restarts this timer, up to
-- | `lockResets` times (`touched`), so the player cannot stall forever.
fallTick :: Env -> Number -> Board -> Step
fallTick env dt b0 =
  let
    gi = speed env b0
    b1 = if b0.soft && not (grounded b0) then b0 { lockT = 0.0 } else b0
    fallOne bb = bb { cur = map lowered bb.cur, score = bb.score + (if bb.soft then softDropPoints else 0) }
    -- one row of fall per `gi` of accumulated time
    drop bb
      | bb.acc < gi = bb
      | otherwise = drop ((if grounded bb then bb else fallOne bb) { acc = bb.acc - gi })
    b2 = drop (b1 { acc = b1.acc + dt })
  in
    if grounded b2 then
      let
        b3 = b2 { acc = 0.0, lockT = b2.lockT + dt }
      in
        if b3.lockT > (if b3.soft then softLockMs else lockMs) then lock b3 else quiet b3
    else quiet b2

-- | A CPU board presses one key towards its planned placement every few
-- | moments, then drops the pair.
-- | `ai.t` counts up from a negative start (the CPU's pause, `AI.plan`/`noWait`/`hold`);
-- | when it reaches the CPU's step time a key is pressed: first turns, then moves, then
-- | the drop. `tries` counts blocked keys; at `maxTries` the CPU gives up and just drops.
think :: Env -> Number -> Board -> Step
think env dt b = case b.ai, b.cur, b.cpu of
  Just a, Just c, Just lv ->
    let
      t = a.t + dt
      tr = AI.traits env.styles lv
    in
      if t < (if env.quick then 0.0 else tr.stepMs) then quiet (b { ai = Just a { t = t } })
      else
        let
          -- garbage may have been announced since the pair appeared
          p = heed env b lv a
          b0 = b { aim = map (_ { feat = p.feat }) b.aim }
          a0 = p { t = 0.0, presses = p.presses + 1 }
          -- what a key made of the board; where the pair was in the way, only `tries` goes up
          press moved tries = quiet case moved of
            Just b' -> b' { ai = Just a0 }
            Nothing -> b0 { ai = Just a0 { tries = tries } }
        in
          if c.r /= p.r && p.tries < maxTries then
            press (rotate (turnTowards p.r c.r) b0) (p.tries + 1)
          else if c.x /= p.x && p.tries < maxTries then
            press (move (if p.x > c.x then 1 else -1) b0) maxTries
          else if tr.drop == dropAtOnce then hardDrop (b0 { ai = Nothing })
          else quiet (b0 { ai = Nothing, soft = tr.drop == pressDown })
  _, _, _ -> quiet b

-- ---- the falling pair ----

-- | Put a jelly in a cell. One above the top edge (`y` below 0) is dropped.
setCell :: Int -> Int -> Cell -> Grid -> Grid
setCell x y c = setAt (ix x y) (Just c)

-- | The colour of a cell that is known to hold a jelly.
colourIx :: Grid -> Int -> Int
colourIx g i = maybe 0 _.c (cellIx g i)

-- | Where the pair's second jelly is: beside the pivot, on the side the turn says.
childOf :: Piece -> Tuple Int Int
childOf p = Tuple (p.x + dxOf p.r) (p.y + dyOf p.r)

-- | Whether a jelly could be there: inside the board (or above its top edge) and nothing in the
-- | way.
free :: Grid -> Int -> Int -> Boolean
free g x y = x >= 0 && x < cols && y < rows && (y < 0 || isNothing (cellAt g x y))

-- | Whether both jellies of a pair could be where they are.
fits :: Grid -> Piece -> Boolean
fits g p = let Tuple cx cy = childOf p in free g p.x p.y && free g cx cy

-- | The pair one row further down.
lowered :: Piece -> Piece
lowered p = p { y = p.y + 1 }

-- | Whether the pair rests on something and cannot fall further (also when there is none).
grounded :: Board -> Boolean
grounded b = case b.cur of
  Nothing -> true
  Just c -> not (fits b.grid (lowered c))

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
        -- upright: the lower of the two lands first, the other on top of it
        let Tuple lower upper = if cur.r == 0 then Tuple cur.a cur.b else Tuple cur.b cur.a
        in [ { x: cur.x, y: ly, c: lower }, { x: cur.x, y: ly - 1, c: upper } ]
      -- side by side: each falls in its own column
      else [ { x: cur.x, y: ly, c: cur.a }, { x: cx, y: landRow b.grid cx, c: cur.b } ]

-- | The stack has reached just below the spawn point.
inDanger :: Board -> Boolean
inDanger b = isJust (cellAt b.grid spawnX (spawnY + 1)) || isJust (cellAt b.grid spawnX (spawnY + 2))

-- | After a move or turn, a pair that rests waits anew before it locks, but only `lockResets`
-- | times.
touched :: Board -> Board
touched b = if grounded b && b.lockMoves < lockResets then b { lockT = 0.0, lockMoves = b.lockMoves + 1 } else b

-- | Move the pair sideways by `d` columns; Nothing if it does not fit.
move :: Int -> Board -> Maybe Board
move d b = case b.cur of
  Just c | b.phase == Fall ->
    let p = c { x = c.x + d }
    in if fits b.grid p then Just (touched b { cur = Just p }) else Nothing
  _ -> Nothing

-- | Turn the pair (+1 / -1), to the first of the places it may take (`turned`) that is free.
rotate :: Int -> Board -> Maybe Board
rotate dir b = case b.cur of
  Just c | b.phase == Fall ->
    turned dir c # find (\p -> p.y >= 0 && fits b.grid p) # map \p -> touched b { cur = Just p }
  _ -> Nothing
