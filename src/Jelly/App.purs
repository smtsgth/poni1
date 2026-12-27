-- | The running page's state, shared by the game flow, input and screens.
module Jelly.App
  ( App, Watching, G, GRow, newApp
  , PadSt, padReleased
  , follow, refresh, seatsInPlay, Own, loadOwn, loadSets, cpuNameAt, ruleOf, weightsOf, stylesOf, playsCard, envOf, ensurePairs
  , modifyBoard, stopSoftDrop, forFirstHuman
  , withView, draw, relayout, randomTheme
  ) where

import Prelude

import Data.Array (find, length, (!!), (..))
import Data.Array as Array
import Data.Foldable (for_, sequence_)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import FFI.Worker (Worker)
import Jelly.AI (Memory, brainOf)
import Jelly.Brains (openBrain)
import Jelly.Config (Traits, neuralLevel, noMinChain)
import Jelly.Core (Board, Pair, nColors)
import Jelly.Dom (Pad, padIdle, setTextId)
import Jelly.Ids as Id
import Jelly.Logic (Action, Env)
import Jelly.Look (tiles)
import Jelly.Music as Music
import Jelly.Players (Keys, Seat(..), cpuName, defaultSeat, isOrdinary)
import Jelly.Records (Replay)
import Jelly.Replay (Cursor, Tape)
import Jelly.Settings (Choices, Settings)
import Jelly.Settings as S
import Jelly.Text as T
import Jelly.View (BoardView, Sizes, drawView)
import Jelly.View as View
import Record (merge)

-- | A controller's buttons last frame, with auto-repeat timers for left and right.
type PadSt = { buttons :: Pad, repL :: Number, repR :: Number }

-- | The choices (`Jelly.Settings`) and how the game stands.
type G = Record GRow

-- | Its fields: every choice of the settings, and how the game stands.
type GRow =
  Choices
    ( running :: Boolean
    , paused :: Boolean
    , elapsed :: Number -- ms since the game began
    , keys :: Array Keys -- of each seat
    , last :: Number -- when the last frame was drawn
    , sideT :: Number -- ms since the side panel's numbers were last refreshed
    , hold :: Maybe { act :: Action, t :: Number } -- touch button held down
    , training :: Boolean -- the neural CPU is practising in the background
    )

-- | A replay being shown: where each board stands, how many times faster it runs, and what
-- | follows once its end has been seen.
type Watching = { replay :: Replay, cursors :: Array Cursor, speed :: Int, after :: Effect Unit }

-- | What the seat of a CPU has chosen for it: weights if it is a neural one, a kept set of
-- | settings if it is an ordinary one (Nothing: it plays by what is in use).
type Own = { weights :: Maybe Memory, set :: Maybe { name :: String, styles :: Array Traits } }

-- | The state of the running page, all in mutable references (`Ref`) so that event handlers
-- | and the frame loop share it.
type App =
  { g :: Ref G
  , boards :: Ref (Array Board)
  , views :: Ref (Array BoardView) -- the boards' page elements
  , sizes :: Ref Sizes
  , pairs :: Ref (Array (Array Pair)) -- of each board, its queue of falling pairs
  , pads :: Ref (Array PadSt)
  , music :: Music.Player -- it shows what it is doing
  , brain :: Ref Memory -- the neural CPU's weights on the card: those that learn
  , own :: Ref (Array Own) -- of each board, what its seat has chosen instead
  , tapes :: Ref (Array Tape) -- what each board of the game has done, for the records
  , watching :: Ref (Maybe Watching) -- the replay being shown, if one is
  , workers :: Ref (Array Worker) -- the practice workers, while they run
  , parts :: Ref (Array (Effect Unit)) -- the parts of the page that follow the state (`follow`)
  , thinker :: Ref (Maybe (Maybe Worker)) -- the worker that does a neural CPU's looking ahead: not asked for yet, unavailable, or running
  }

-- | How many pairs are made ready beyond the furthest board, so a CPU can see the next.
pairsAhead :: Int
pairsAhead = 4

-- | Build the state from the saved settings.
newApp :: Settings -> Effect App
newApp set = do
  g <- Ref.new (merge set.choices { running: false, paused: false, elapsed: 0.0, keys: [], last: 0.0, sideT: 0.0, hold: Nothing, training: false })
  -- the boards and all that goes with them come with the first game (`Game.build`)
  boards <- Ref.new []
  views <- Ref.new []
  sizes <- Ref.new { s: 1.0, h: 1.0, nxw: 1.0, nxh: 1.0 }
  pairs <- Ref.new []
  pads <- Ref.new []
  music <- Music.newMusic set.bgm (setTextId Id.nowPlaying)
  brain <- Ref.new set.brain
  own <- Ref.new []
  workers <- Ref.new []
  thinker <- Ref.new Nothing
  tapes <- Ref.new []
  watching <- Ref.new Nothing
  -- the parts of the page add themselves (`follow`)
  parts <- Ref.new []
  pure { g, boards, views, sizes, pairs, pads, music, brain, own, tapes, watching, workers, parts, thinker }

-- | A part of the page that follows the state: `look` reads what it depends on and `show` draws
-- | it. Whoever changes the state need not know who shows it: every frame each part looks
-- | (`refresh`), and those for which something is different from what they last drew draw again.
-- | So `look` must be quick, and give all that `show` depends on. The parts look in the order
-- | in which they were set up: one that fills what another makes comes after it.
follow :: forall a. Eq a => App -> Effect a -> (a -> Effect Unit) -> Effect Unit
follow app look show = do
  drawn <- Ref.new Nothing
  let
    part = do
      now <- look
      before <- Ref.read drawn
      when (before /= Just now) do
        Ref.write (Just now) drawn
        show now
  Ref.modify_ (_ <> [ part ]) app.parts

-- | Let every part look, and draw what has changed.
refresh :: App -> Effect Unit
refresh app = Ref.read app.parts >>= sequence_

-- | A controller with nothing pressed and no repeat running.
padReleased :: PadSt
padReleased = { buttons: padIdle, repL: 0.0, repR: 0.0 }

-- | Who sits at the boards of this game: the first of the four seats, as many as there are
-- | players.
seatsInPlay :: G -> Array Seat
seatsInPlay g = map (\i -> fromMaybe (defaultSeat i) (g.seats !! i)) (0 .. (g.players - 1))

-- | Change board `i`, if it exists.
modifyBoard :: App -> Int -> (Board -> Board) -> Effect Unit
modifyBoard app i f = Ref.modify_ (map (\b -> if b.idx == i then f b else b)) app.boards

-- | Let go of the down key: the pair falls at its usual speed again.
stopSoftDrop :: App -> Int -> Effect Unit
stopSoftDrop app i = modifyBoard app i (_ { soft = false })

-- | Do something with the board of the first person playing, if any (touch controls drive it).
forFirstHuman :: App -> (Int -> Effect Unit) -> Effect Unit
forFirstHuman app act = Ref.read app.boards >>= \bs -> for_ (find (\b -> isNothing b.cpu) bs) (act <<< _.idx)

-- | The 連鎖縛り in force: the chosen one in a match, none when playing alone (there is
-- | nobody to send garbage to, so the CPU need not wait for longer chains).
ruleOf :: G -> Int
ruleOf g = if g.players > 1 then g.minChain else noMinChain

-- | Read what the seats have chosen, for new boards. Chosen weights do not learn.
loadOwn :: App -> Effect Unit
loadOwn app = do
  g <- Ref.read app.g
  own <- for (Array.zip (seatsInPlay g) g.weights) case _ of
    Tuple seat (Just id) | seat == Cpu neuralLevel -> openBrain id <#> \m -> { weights: map (_ { learn = false }) m, set: Nothing }
    _ -> pure { weights: Nothing, set: Nothing }
  Ref.write own app.own
  loadSets app

-- | Read the kept sets of settings again (one never saved to counts as none).
loadSets :: App -> Effect Unit
loadSets app = do
  g <- Ref.read app.g
  sets <- for (Array.zip (seatsInPlay g) g.seatSets) case _ of
    Tuple seat (Just k) | isOrdinary seat -> S.hasStyles k >>=
      if _ then Just <$> ({ name: _, styles: _ } <$> S.get (S.slotNameChoice k) <*> S.get (S.stylesChoice k))
      else pure Nothing
    _ -> pure Nothing
  Ref.modify_ (\own -> Array.zipWith (_ { set = _ }) own sets) app.own

-- | What the seat at board `i` has chosen for itself (nothing for a board that does not exist).
ownOf :: App -> Int -> Effect Own
ownOf app i = fromMaybe { weights: Nothing, set: Nothing } <<< (_ !! i) <$> Ref.read app.own

-- | What the CPU of level `lv` at board `i` is called: by the name of its weights if its seat
-- | has chosen some, else by its strength, with the name of the kept settings if its seat has
-- | chosen those.
cpuNameAt :: App -> Int -> Int -> Effect String
cpuNameAt app i lv = ownOf app i <#> case _ of
  { weights: Just m } -> m.name
  { set: Just s } -> T.cpuWithSet (cpuName lv) s.name
  _ -> cpuName lv

-- | The weights a neural CPU at board `i` plays with: those its seat has chosen, else those on
-- | the card. (If they are the same ones, the card has them as they are now, still learning.)
weightsOf :: App -> Int -> Effect Memory
weightsOf app i = do
  card <- Ref.read app.brain
  own <- ownOf app i
  pure case own.weights of
    Just m | m.id /= card.id -> m
    _ -> card

-- | Whether board `i` plays with the weights on the card, which are the ones that learn.
playsCard :: App -> Int -> Effect Boolean
playsCard app i = do
  card <- Ref.read app.brain
  own <- weightsOf app i
  pure (own.id == card.id)

-- | How the ordinary CPUs play at board `i`: by the set its seat has chosen, else by the
-- | settings in use.
stylesOf :: App -> Int -> Effect (Array Traits)
stylesOf app i = do
  g <- Ref.read app.g
  own <- ownOf app i
  pure (maybe g.styles _.styles own.set)

-- | What board `i` needs to know for one update (`Logic.Env`): the current choices and what
-- | all boards share. `ask` is on whenever the neural CPU thinks ahead, so that its look-ahead
-- | is run in a worker (`Game.think`).
envOf :: App -> Int -> Effect Env
envOf app i = do
  g <- Ref.read app.g
  ps <- Ref.read app.pairs
  m <- weightsOf app i
  styles <- stylesOf app i
  bs <- Ref.read app.boards
  pure
    -- what is the board's own: its pairs, and how the CPU on it plays
    { pairs: fromMaybe [] (ps !! i), players: g.players, elapsed: g.elapsed
    , brain: Just (brainOf g.think m), styles, minChain: ruleOf g, alarm: g.alarm, chains: g.chains, ask: true
    -- what is the same for all
    , quick: g.quick, grid: g.grid, pop: g.pop, drop: g.drop, wait: g.wait
    -- those it can still send garbage to
    , rivals: Array.filter (\o -> o.idx /= i && o.alive) bs
    }

-- | Each board draws from a queue of its own (colours picked at random when first needed);
-- | keep it at least `pairsAhead` beyond where its board is.
ensurePairs :: App -> Effect Unit
ensurePairs app = do
  bs <- Ref.read app.boards
  ps <- Ref.read app.pairs
  -- every board has its own pairs, drawn as they are needed
  queues <- for bs \b -> extend (b.qi + pairsAhead) (fromMaybe [] (ps !! b.idx))
  Ref.write queues app.pairs
  where
  extend need queue
    | length queue >= need = pure queue
    | otherwise = do
        a <- randomInt 0 (nColors - 1)
        b <- randomInt 0 (nColors - 1)
        extend need (Array.snoc queue { a, b })

-- | Run an action on the screen part of board `i`, if it exists.
withView :: App -> Int -> (BoardView -> Effect Unit) -> Effect Unit
withView app i f = Ref.read app.views >>= \vs -> for_ (vs !! i) f

-- | One of the boards' patterns, picked at random.
randomTheme :: Effect Int
randomTheme = randomInt 0 (length tiles - 1)

-- | Paint every board for time `now` (called each animation frame).
draw :: App -> Number -> Effect Unit
draw app now = do
  bs <- Ref.read app.boards
  vs <- Ref.read app.views
  z <- Ref.read app.sizes
  for_ (Array.zip vs bs) \(Tuple v b) -> do
    env <- envOf app b.idx
    drawView v z now env b

-- | Fit the boards to the window again.
relayout :: App -> Effect Unit
relayout app = do
  Ref.read app.views >>= View.layout >>= flip Ref.write app.sizes
  -- resizing a canvas blanks it, so repaint now in case frames are not drawing
  Ref.read app.g >>= \g -> draw app g.last
