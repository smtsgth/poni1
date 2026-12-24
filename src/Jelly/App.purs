-- | The running app's state, shared by the game flow, input and screens.
module Jelly.App
  ( PadSt
  , G
  , App
  , newApp
  , padIdle
  , seatsInPlay
  , modifyBoard
  , stopSoftDrop
  , firstHuman
  , envOf
  , ruleOf
  , ensurePairs
  , withView
  , draw
  , applyTile
  , relayout
  ) where

import Prelude

import Data.Array (find, length, (!!), (..))
import Data.Array as Array
import Data.Foldable (for_, maximum)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import FFI.Worker (Worker)
import Jelly.AI.Neural (Memory, brainOf)
import Jelly.Config (noMinChain, thinkLight)
import Jelly.Core (Board, Pair, nColors)
import Jelly.Dom (Pad, byId, setAttr, setText)
import Jelly.Ids as Id
import Jelly.Logic (Action, Env)
import Jelly.Music as Music
import Jelly.Players (Keys, Seat, defaultSeat)
import Jelly.Settings (Settings)
import Jelly.Backgrounds (tileAt)
import Jelly.View (BoardView, Sizes, drawView)
import Jelly.View as View

-- | The state of the running page, all in mutable references (`Ref`) so that event handlers
-- | and the frame loop share it: `g` the settings and game flags, `boards`/`views` the
-- | players' boards and their page elements, `pairs` the shared queue of falling pairs, `pads`
-- | the controllers, `music` the player, `brain` the neural CPU in use, and the workers.
-- |
-- | A controller's buttons last frame, with auto-repeat timers for left and right.
type PadSt = { buttons :: Pad, repL :: Number, repR :: Number }

-- | The game's own state and the choices that can change during play.
type G =
  { running :: Boolean
  , paused :: Boolean
  , elapsed :: Number
  , theme :: Int -- the board background, an index into the tiles
  , page :: Int -- the page background, an index into the paintings
  , randomTheme :: Boolean
  , hi :: Int
  , players :: Int
  , seats :: Array Seat -- all four, even when fewer play
  , keys :: Array Keys
  , last :: Number
  , sideT :: Number
  , hold :: Maybe { act :: Action, t :: Number } -- touch button held down
  , quick :: Boolean -- CPUs act with no delay
  , grid :: Boolean -- dots on the board
  , pop :: Number -- ms a cleared jelly takes to vanish
  , wait :: Number -- extra ms a CPU waits before moving
  , think :: Int -- how hard the neural CPU thinks (`thinkLight` .. `thinkBest`)
  , minChain :: Int -- the shortest chain that sends garbage (連鎖縛り; 1 = no rule)
  , alarm :: Int -- announced garbage that makes a holding CPU pop what it can
  , drop :: Number -- ms a jelly takes to fall one row
  , training :: Boolean -- the neural CPU is practising in the background
  }

type App =
  { g :: Ref G
  , boards :: Ref (Array Board)
  , views :: Ref (Array BoardView)
  , sizes :: Ref Sizes
  , pairs :: Ref (Array Pair)
  , pads :: Ref (Array PadSt)
  , music :: Ref Music.MState
  , brain :: Ref Memory
  , workers :: Ref (Array Worker) -- the practice workers, while they run
  , thinker :: Ref (Maybe (Maybe Worker)) -- the worker that does a neural CPU's looking ahead: not asked for yet, unavailable, or running
  , notify :: String -> Effect Unit -- shows what the music is doing
  }

-- | How many pairs are made ready beyond the furthest board, so a CPU can see the next.
pairsAhead :: Int
pairsAhead = 4

-- | Build the state from the saved settings. The music's status line is the element `Id.nowPlaying`.
newApp :: Settings -> Effect App
newApp set = do
  g <- Ref.new
    { running: false, paused: false, elapsed: 0.0
    , theme: set.theme, page: set.page, randomTheme: set.randomTheme, hi: set.hi
    , players: set.players, seats: set.seats
    , keys: [], last: 0.0, sideT: 0.0, hold: Nothing, quick: set.quick, grid: set.grid, pop: set.pop, drop: set.drop, wait: set.wait, think: set.think, minChain: set.minChain, alarm: set.alarm, training: false
    }
  boards <- Ref.new []
  views <- Ref.new []
  sizes <- Ref.new { s: 1.0, h: 1.0, nxw: 1.0, nxh: 1.0 }
  pairs <- Ref.new []
  pads <- Ref.new []
  music <- Music.newMusic set.bgm
  brain <- Ref.new set.brain
  workers <- Ref.new []
  thinker <- Ref.new Nothing
  nowEl <- byId Id.nowPlaying
  pure { g, boards, views, sizes, pairs, pads, music, brain, workers, thinker, notify: setText nowEl }

padIdle :: PadSt
padIdle =
  { buttons: { ok: false, l: false, r: false, d: false, h: false, rr: false, rl: false }
  , repL: 0.0
  , repR: 0.0
  }

seatsInPlay :: G -> Array Seat
seatsInPlay g = map (\i -> fromMaybe (defaultSeat i) (g.seats !! i)) (0 .. (g.players - 1))

modifyBoard :: App -> Int -> (Board -> Board) -> Effect Unit
modifyBoard app i f = Ref.modify_ (map (\b -> if b.idx == i then f b else b)) app.boards

stopSoftDrop :: App -> Int -> Effect Unit
stopSoftDrop app i = modifyBoard app i (_ { soft = false })

-- | The board of the first person playing, if any (touch controls drive it).
firstHuman :: App -> Effect (Maybe Int)
firstHuman app = map _.idx <<< find (\b -> isNothing b.cpu) <$> Ref.read app.boards

-- | The 連鎖縛り in force: the chosen one in a match, none when playing alone (there is
-- | nobody to send garbage to, so the CPU need not wait for longer chains).
ruleOf :: G -> Int
ruleOf g = if g.players > 1 then g.minChain else noMinChain

-- | The settings and shared state a board needs for one update (`Logic.Env`), taken
-- | from the current game settings. `ask` is on whenever the neural CPU thinks ahead,
-- | so that its look-ahead is run in a worker (`Game.think`).
envOf :: App -> Effect Env
envOf app = do
  g <- Ref.read app.g
  ps <- Ref.read app.pairs
  m <- Ref.read app.brain
  pure { pairs: ps, players: g.players, elapsed: g.elapsed, brain: Just (brainOf g.think m), quick: g.quick, grid: g.grid, pop: g.pop, drop: g.drop, wait: g.wait, ask: g.think > thinkLight, minChain: ruleOf g, alarm: g.alarm }

-- | Every board draws from the same queue of pairs (colours picked at random when first
-- | needed); keep it at least `pairsAhead` beyond the furthest board.
ensurePairs :: App -> Effect Unit
ensurePairs app = do
  bs <- Ref.read app.boards
  ps <- Ref.read app.pairs
  let need = fromMaybe 0 (maximum (map _.qi bs)) + pairsAhead
  when (length ps < need) do
    a <- randomInt 0 (nColors - 1)
    b <- randomInt 0 (nColors - 1)
    Ref.write (Array.snoc ps { a, b }) app.pairs
    ensurePairs app

-- | Run an action on the screen part of board `i`, if it exists.
withView :: App -> Int -> (BoardView -> Effect Unit) -> Effect Unit
withView app i f = Ref.read app.views >>= \vs -> for_ (vs !! i) f

-- | Give every board the tiled background that is chosen.
applyTile :: App -> Effect Unit
applyTile app = do
  g <- Ref.read app.g
  vs <- Ref.read app.views
  for_ vs \v -> setAttr v.bgEl "data-tile" (tileAt g.theme).code

-- | Paint every board for time `now` (called each animation frame).
draw :: App -> Number -> Effect Unit
draw app now = do
  bs <- Ref.read app.boards
  vs <- Ref.read app.views
  z <- Ref.read app.sizes
  env <- envOf app
  for_ (Array.zip vs bs) \(Tuple v b) -> drawView v z now env b

-- | Fit the boards to the window again.
relayout :: App -> Effect Unit
relayout app = do
  Ref.read app.views >>= View.layout >>= flip Ref.write app.sizes
  -- resizing a canvas blanks it, so repaint now in case frames are not drawing
  Ref.read app.g >>= \g -> draw app g.last
