-- | Choices remembered between visits (kept in the browser's local storage).
-- |
-- | Each choice is one key (listed in `key` below), stored as text. `load` reads them all
-- | when the page opens and fixes anything out of range (a choice that no longer exists, a
-- | number outside its limits) by falling back to the first or the nearest allowed value;
-- | each `save...` writes one choice when it changes. The limits are in `Jelly.Config`.
-- | The neural CPU's weights are kept separately (`Jelly.Brains`).
module Jelly.Settings
  ( Settings
  , load
  , saveHi
  , saveTheme
  , saveRandomTheme
  , savePlayers
  , saveSeats
  , saveBgm
  , saveVolume
  , saveSfxVolume
  , savePop
  , saveWait
  , saveThink
  , saveMinChain
  , saveAlarm
  , randomTile
  , saveDrop
  , savePage
  , saveQuick
  , saveGrid
  ) where

import Prelude

import Data.Array (length, mapMaybe, (..))
import Data.Int (fromString)
import Data.Maybe (fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Effect (Effect)
import Jelly.Config (alarmAt, alarmMax, alarmMin, defaultSfxVolume, defaultVolume, fallMs, fallMsMax, maxMinChain, maxPlayers, noMinChain, popMs, popMsMax, thinkBest, thinkLight, waitMaxMs)
import Jelly.Dom (flagText, isFlagOn, storeGet, storeSet)
import Jelly.AI.Neural (Memory)
import Jelly.Brains (loadBrain)
import Jelly.Music (Bgm(..), bgmCode, parseBgm)
import Jelly.Players (Seat, defaultSeat, parseSeat, seatCode)
import Jelly.Backgrounds (names, tiles)

type Settings =
  { hi :: Int
  , theme :: Int
  , randomTheme :: Boolean
  , players :: Int
  , seats :: Array Seat
  , bgm :: Bgm
  , volume :: Number
  , sfxVolume :: Number
  , page :: Int
  , brain :: Memory
  , quick :: Boolean
  , grid :: Boolean
  , pop :: Number
  , drop :: Number
  , wait :: Number
  , think :: Int
  , minChain :: Int
  , alarm :: Int
  }

-- | Where each choice is stored.
key ::
  { hi :: String, tile :: String, bgMode :: String, players :: String, seats :: String, bgm :: String
  , volume :: String, sfxVolume :: String, page :: String, quick :: String, grid :: String, pop :: String
  , drop :: String, wait :: String, think :: String, minChain :: String, alarm :: String
  }
key =
  { hi: "jelly-hi"
  , tile: "jelly-tile"
  , bgMode: "jelly-bgmode" -- `fixedTile` or `randomTile`
  , players: "jelly-n"
  , seats: "jelly-slots2" -- the seat codes, comma-separated
  , bgm: "jelly-bgm"
  , volume: "jelly-vol"
  , sfxVolume: "jelly-sfxvol"
  , page: "jelly-pagebg"
  , quick: "jelly-quick" -- CPUs without delay
  , grid: "jelly-grid" -- the dots on the board
  , pop: "jelly-pop" -- ms
  , drop: "jelly-drop" -- ms
  , wait: "jelly-wait" -- extra CPU pause, ms
  , think: "jelly-think" -- how hard the neural CPU thinks
  , minChain: "jelly-minchain" -- 連鎖縛り
  , alarm: "jelly-alarm" -- announced garbage that makes a holding CPU pop
  }

-- | Whether the board pattern stays or changes with every game.
fixedTile :: String
fixedTile = "fixed"

randomTile :: String
randomTile = "rand"

-- | A saved list position, or the first one if the list has changed since (for instance
-- | after a background was removed).
inRange :: Int -> Int -> Int
inRange n i = if i >= 0 && i < n then i else 0

load :: Effect Settings
load = do
  hi <- storeGet key.hi "0"
  theme <- storeGet key.tile "0"
  bgMode <- storeGet key.bgMode fixedTile
  n <- storeGet key.players "1"
  seats <- storeGet key.seats ""
  bgm <- storeGet key.bgm (bgmCode AllSongs)
  vol <- storeGet key.volume (show defaultVolume)
  sfxVol <- storeGet key.sfxVolume (show defaultSfxVolume)
  page <- storeGet key.page "0"
  brain <- loadBrain
  quick <- storeGet key.quick (flagText false)
  grid <- storeGet key.grid (flagText true)
  pop <- storeGet key.pop (show popMs)
  drop <- storeGet key.drop (show fallMs)
  wait <- storeGet key.wait "0"
  think <- storeGet key.think (show thinkLight)
  minChain <- storeGet key.minChain (show noMinChain)
  alarm <- storeGet key.alarm (show alarmAt)
  let
    codes = split (Pattern ",") seats
    parsed = mapMaybe parseSeat codes
  pure
    { hi: fromMaybe 0 (fromString hi)
    , theme: inRange (length tiles) (fromMaybe 0 (fromString theme))
    , randomTheme: bgMode == randomTile
    , players: max 1 (min maxPlayers (fromMaybe 1 (fromString n)))
    , seats: if length codes == maxPlayers && length parsed == maxPlayers then parsed else map defaultSeat (0 .. (maxPlayers - 1))
    , bgm: parseBgm bgm
    , volume: fromMaybe defaultVolume (Number.fromString vol)
    , sfxVolume: fromMaybe defaultSfxVolume (Number.fromString sfxVol)
    , page: inRange (length names) (fromMaybe 0 (fromString page))
    , brain
    , quick: isFlagOn quick
    , grid: isFlagOn grid
    , pop: max 0.0 (min popMsMax (fromMaybe popMs (Number.fromString pop)))
    , drop: max 0.0 (min fallMsMax (fromMaybe fallMs (Number.fromString drop)))
    , wait: max 0.0 (min waitMaxMs (fromMaybe 0.0 (Number.fromString wait)))
    , think: max thinkLight (min thinkBest (fromMaybe thinkLight (fromString think)))
    , minChain: max noMinChain (min maxMinChain (fromMaybe noMinChain (fromString minChain)))
    , alarm: max alarmMin (min alarmMax (fromMaybe alarmAt (fromString alarm)))
    }

saveHi :: Int -> Effect Unit
saveHi = storeSet key.hi <<< show

saveTheme :: Int -> Effect Unit
saveTheme t = do
  storeSet key.tile (show t)
  storeSet key.bgMode fixedTile

saveRandomTheme :: Effect Unit
saveRandomTheme = storeSet key.bgMode randomTile

savePlayers :: Int -> Effect Unit
savePlayers = storeSet key.players <<< show

saveSeats :: Array Seat -> Effect Unit
saveSeats = storeSet key.seats <<< joinWith "," <<< map seatCode

saveBgm :: Bgm -> Effect Unit
saveBgm = storeSet key.bgm <<< bgmCode

saveSfxVolume :: Number -> Effect Unit
saveSfxVolume = storeSet key.sfxVolume <<< show

saveVolume :: Number -> Effect Unit
saveVolume = storeSet key.volume <<< show

saveDrop :: Number -> Effect Unit
saveDrop = storeSet key.drop <<< show

saveThink :: Int -> Effect Unit
saveThink = storeSet key.think <<< show

saveMinChain :: Int -> Effect Unit
saveMinChain = storeSet key.minChain <<< show

saveAlarm :: Int -> Effect Unit
saveAlarm = storeSet key.alarm <<< show

saveWait :: Number -> Effect Unit
saveWait = storeSet key.wait <<< show

savePop :: Number -> Effect Unit
savePop = storeSet key.pop <<< show

saveQuick :: Boolean -> Effect Unit
saveQuick = storeSet key.quick <<< flagText

saveGrid :: Boolean -> Effect Unit
saveGrid = storeSet key.grid <<< flagText

savePage :: Int -> Effect Unit
savePage = storeSet key.page <<< show
