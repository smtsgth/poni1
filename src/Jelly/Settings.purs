-- | Choices remembered between visits (kept in the browser's local storage).
-- |
-- | Each is a `Choice`: the key it is stored under, and how it is read from that text and
-- | written to it. Reading always gives something allowed: what is missing, no longer on offer
-- | or outside its limits (`Jelly.Config`) becomes the usual value or the nearest limit.
-- | `load` reads them all when the page opens, and `save` writes one when it changes. The
-- | neural CPU's weights are kept separately (`Jelly.Brains`).
module Jelly.Settings
  ( Choices, Settings, load
  , Choice, save, saveTheme, randomTile
  , hiChoice, playersChoice, seatsChoice, minChainChoice
  , randomThemeChoice, pageChoice, gridChoice
  , popChoice, dropChoice, quickChoice, waitChoice, thinkChoice, alarmChoice
  , bgmChoice, volumeChoice, sfxVolumeChoice
  ) where

import Prelude

import Data.Array (length, mapMaybe, (..))
import Data.Int (fromString)
import Data.Maybe (fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Effect (Effect)
import Jelly.AI (Memory)
import Jelly.Backgrounds (names, tiles)
import Jelly.Brains (loadBrain)
import Jelly.Config (alarmAt, alarmMax, alarmMin, defaultSfxVolume, defaultVolume, fallMs, fallMsMax, maxMinChain, maxPlayers, noMinChain, popMs, popMsMax, thinkBest, thinkLight, waitMaxMs)
import Jelly.Dom (flagText, isFlagOn, storeGet, storeSet)
import Jelly.Music (Bgm, bgmCode, parseBgm)
import Jelly.Players (Seat, defaultSeat, parseSeat, seatCode)

-- | What the running game goes by (`Jelly.App` adds its own state to these).
type Choices r =
  ( hi :: Int -- the high score
  , players :: Int
  , seats :: Array Seat -- all four, even when fewer play
  , minChain :: Int -- the shortest chain that sends garbage (連鎖縛り; 1 = no rule)
  , theme :: Int -- the board background, an index into the tiles
  , randomTheme :: Boolean -- another one with every game
  , page :: Int -- the page background, an index into the paintings
  , grid :: Boolean -- dots on the board
  , pop :: Number -- ms a cleared jelly takes to vanish
  , drop :: Number -- ms a jelly takes to fall one row
  , quick :: Boolean -- CPUs act with no delay
  , wait :: Number -- extra ms a CPU waits before moving
  , think :: Int -- how hard the neural CPU thinks (`thinkLight` .. `thinkBest`)
  , alarm :: Int -- announced garbage that makes a holding CPU pop what it can
  | r
  )

-- | Everything that is read when the page opens.
type Settings =
  { choices :: { | Choices () }
  , bgm :: Bgm
  , volume :: Number
  , sfxVolume :: Number
  , brain :: Memory
  }

load :: Effect Settings
load = do
  hi <- get hiChoice
  players <- get playersChoice
  seats <- get seatsChoice
  minChain <- get minChainChoice
  theme <- get themeChoice
  randomTheme <- get randomThemeChoice
  page <- get pageChoice
  grid <- get gridChoice
  pop <- get popChoice
  drop <- get dropChoice
  quick <- get quickChoice
  wait <- get waitChoice
  think <- get thinkChoice
  alarm <- get alarmChoice
  bgm <- get bgmChoice
  volume <- get volumeChoice
  sfxVolume <- get sfxVolumeChoice
  brain <- loadBrain
  pure
    { choices: { hi, players, seats, minChain, theme, randomTheme, page, grid, pop, drop, quick, wait, think, alarm }
    , bgm, volume, sfxVolume, brain
    }

-- ---- kinds of choices ----

-- | `read` is given an empty text when nothing is stored.
type Choice a = { key :: String, read :: String -> a, write :: a -> String }

get :: forall a. Choice a -> Effect a
get c = c.read <$> storeGet c.key ""

save :: forall a. Choice a -> a -> Effect Unit
save c = storeSet c.key <<< c.write

-- | A number between two limits, and what it is at first.
whole :: String -> Int -> Int -> Int -> Choice Int
whole key lo hi start = { key, read: max lo <<< min hi <<< fromMaybe start <<< fromString, write: show }

amount :: String -> Number -> Number -> Number -> Choice Number
amount key lo hi start = { key, read: max lo <<< min hi <<< fromMaybe start <<< Number.fromString, write: show }

-- | On or off, and which it is at first.
switch :: String -> Boolean -> Choice Boolean
switch key start = { key, read: \s -> if s == "" then start else isFlagOn s, write: flagText }

-- | A place in a list of `n` things: the first one if the list has become shorter since.
place :: String -> Int -> Choice Int
place key n = { key, read: \s -> let i = fromMaybe 0 (fromString s) in if i >= 0 && i < n then i else 0, write: show }

-- ---- the choices ----

hiChoice :: Choice Int
hiChoice = whole "jelly-hi" 0 top 0

playersChoice :: Choice Int
playersChoice = whole "jelly-n" 1 maxPlayers 1

-- | The seat codes, comma-separated.
seatsChoice :: Choice (Array Seat)
seatsChoice = { key: "jelly-slots2", read, write: joinWith "," <<< map seatCode }
  where
  read s =
    let
      codes = split (Pattern ",") s
      seats = mapMaybe parseSeat codes
    in
      if length codes == maxPlayers && length seats == maxPlayers then seats else map defaultSeat (0 .. (maxPlayers - 1))

minChainChoice :: Choice Int
minChainChoice = whole "jelly-minchain" noMinChain maxMinChain noMinChain

themeChoice :: Choice Int
themeChoice = place "jelly-tile" (length tiles)

-- | Whether the board's pattern stays or changes with every game.
randomThemeChoice :: Choice Boolean
randomThemeChoice = { key: "jelly-bgmode", read: (_ == randomTile), write: if _ then randomTile else fixedTile }

fixedTile :: String
fixedTile = "fixed"

randomTile :: String
randomTile = "rand"

-- | Choose one board pattern, for good.
saveTheme :: Int -> Effect Unit
saveTheme t = save themeChoice t *> save randomThemeChoice false

pageChoice :: Choice Int
pageChoice = place "jelly-pagebg" (length names)

gridChoice :: Choice Boolean
gridChoice = switch "jelly-grid" true

popChoice :: Choice Number
popChoice = amount "jelly-pop" 0.0 popMsMax popMs

dropChoice :: Choice Number
dropChoice = amount "jelly-drop" 0.0 fallMsMax fallMs

quickChoice :: Choice Boolean
quickChoice = switch "jelly-quick" false

waitChoice :: Choice Number
waitChoice = amount "jelly-wait" 0.0 waitMaxMs 0.0

thinkChoice :: Choice Int
thinkChoice = whole "jelly-think" thinkLight thinkBest thinkLight

alarmChoice :: Choice Int
alarmChoice = whole "jelly-alarm" alarmMin alarmMax alarmAt

bgmChoice :: Choice Bgm
bgmChoice = { key: "jelly-bgm", read: parseBgm, write: bgmCode }

volumeChoice :: Choice Number
volumeChoice = amount "jelly-vol" 0.0 1.0 defaultVolume

sfxVolumeChoice :: Choice Number
sfxVolumeChoice = amount "jelly-sfxvol" 0.0 1.0 defaultSfxVolume
