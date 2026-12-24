-- | Choices remembered between visits (kept in the browser's local storage).
-- |
-- | Each choice is one key (all start with "jelly-"), stored as text. `load` reads them all
-- | when the page opens and fixes anything out of range (a choice that no longer exists, a
-- | number outside its limits) by falling back to the first or the nearest allowed value;
-- | each `save...` writes one choice when it changes. Keys:
-- |   jelly-hi high score          jelly-tile / jelly-bgmode  board pattern (fixed or random)
-- |   jelly-n players (1-4)        jelly-slots2  who sits at each board
-- |   jelly-bgm music mode         jelly-vol / jelly-sfxvol  music and effects volume
-- |   jelly-pagebg page painting   jelly-quick  CPU without delay   jelly-grid  dots
-- |   jelly-pop / jelly-drop  popping and falling time in ms (0-1000 / 0-300)
-- |   jelly-wait  extra CPU pause (0-1000 ms)   jelly-think  neural thinking 0-3
-- |   jelly-minchain  shortest chain that sends garbage (連鎖縛り; 1 = none, up to 8)
-- |   jelly-alarm  announced garbage that makes a holding CPU pop what it can (1-30)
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
  , maxMinChain
  , saveDrop
  , savePage
  , saveQuick
  , saveGrid
  ) where

import Prelude

import Data.Array (length, mapMaybe)
import Data.Int (fromString)
import Data.Maybe (fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Effect (Effect)
import Jelly.Core (alarmAt, fallMs, popMs)
import Jelly.Dom (storeGet, storeSet)
import Jelly.AI.Neural (Memory)
import Jelly.Brains (loadBrain)
import Jelly.Music (Bgm, bgmCode, parseBgm)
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

-- | The strictest 連鎖縛り offered (the teacher CPU builds chains this long).
maxMinChain :: Int
maxMinChain = 8

-- | A saved list position, or the first one if the list has changed since (for instance
-- | after a background was removed).
inRange :: Int -> Int -> Int
inRange n i = if i >= 0 && i < n then i else 0

load :: Effect Settings
load = do
  hi <- storeGet "jelly-hi" "0"
  theme <- storeGet "jelly-tile" "0"
  bgMode <- storeGet "jelly-bgmode" "fixed"
  n <- storeGet "jelly-n" "1"
  seats <- storeGet "jelly-slots2" ""
  bgm <- storeGet "jelly-bgm" "seq"
  vol <- storeGet "jelly-vol" "0.6"
  sfxVol <- storeGet "jelly-sfxvol" "1"
  page <- storeGet "jelly-pagebg" "0"
  brain <- loadBrain
  quick <- storeGet "jelly-quick" "0"
  grid <- storeGet "jelly-grid" "1"
  pop <- storeGet "jelly-pop" (show popMs)
  drop <- storeGet "jelly-drop" (show fallMs)
  wait <- storeGet "jelly-wait" "0"
  think <- storeGet "jelly-think" "0"
  minChain <- storeGet "jelly-minchain" "1"
  alarm <- storeGet "jelly-alarm" (show alarmAt)
  let
    codes = split (Pattern ",") seats
    parsed = mapMaybe parseSeat codes
  pure
    { hi: fromMaybe 0 (fromString hi)
    , theme: inRange (length tiles) (fromMaybe 0 (fromString theme))
    , randomTheme: bgMode == "rand"
    , players: max 1 (min 4 (fromMaybe 1 (fromString n)))
    , seats: if length codes == 4 && length parsed == 4 then parsed else map defaultSeat [ 0, 1, 2, 3 ]
    , bgm: parseBgm bgm
    , volume: fromMaybe 0.6 (Number.fromString vol)
    , sfxVolume: fromMaybe 1.0 (Number.fromString sfxVol)
    , page: inRange (length names) (fromMaybe 0 (fromString page))
    , brain
    , quick: quick == "1"
    , grid: grid == "1"
    , pop: max 0.0 (min 1000.0 (fromMaybe popMs (Number.fromString pop)))
    , drop: max 0.0 (min 300.0 (fromMaybe fallMs (Number.fromString drop)))
    , wait: max 0.0 (min 1000.0 (fromMaybe 0.0 (Number.fromString wait)))
    , think: max 0 (min 3 (fromMaybe 0 (fromString think)))
    , minChain: max 1 (min maxMinChain (fromMaybe 1 (fromString minChain)))
    , alarm: max 1 (min 30 (fromMaybe alarmAt (fromString alarm)))
    }

saveHi :: Int -> Effect Unit
saveHi = storeSet "jelly-hi" <<< show

saveTheme :: Int -> Effect Unit
saveTheme t = do
  storeSet "jelly-tile" (show t)
  storeSet "jelly-bgmode" "fixed"

saveRandomTheme :: Effect Unit
saveRandomTheme = storeSet "jelly-bgmode" "rand"

savePlayers :: Int -> Effect Unit
savePlayers = storeSet "jelly-n" <<< show

saveSeats :: Array Seat -> Effect Unit
saveSeats = storeSet "jelly-slots2" <<< joinWith "," <<< map seatCode

saveBgm :: Bgm -> Effect Unit
saveBgm = storeSet "jelly-bgm" <<< bgmCode

saveSfxVolume :: Number -> Effect Unit
saveSfxVolume = storeSet "jelly-sfxvol" <<< show

saveVolume :: Number -> Effect Unit
saveVolume = storeSet "jelly-vol" <<< show

saveDrop :: Number -> Effect Unit
saveDrop = storeSet "jelly-drop" <<< show

saveThink :: Int -> Effect Unit
saveThink = storeSet "jelly-think" <<< show

saveMinChain :: Int -> Effect Unit
saveMinChain = storeSet "jelly-minchain" <<< show

saveAlarm :: Int -> Effect Unit
saveAlarm = storeSet "jelly-alarm" <<< show

saveWait :: Number -> Effect Unit
saveWait = storeSet "jelly-wait" <<< show

savePop :: Number -> Effect Unit
savePop = storeSet "jelly-pop" <<< show

saveQuick :: Boolean -> Effect Unit
saveQuick q = storeSet "jelly-quick" (if q then "1" else "0")

saveGrid :: Boolean -> Effect Unit
saveGrid q = storeSet "jelly-grid" (if q then "1" else "0")

savePage :: Int -> Effect Unit
savePage = storeSet "jelly-pagebg" <<< show
