-- | Choices remembered between visits (kept in the browser's local storage).
module Jelly.Settings
  ( Settings
  , PageBg
  , load
  , saveHi
  , saveTheme
  , saveRandomTheme
  , savePlayers
  , saveSeats
  , saveBgm
  , saveVolume
  , saveSfxVolume
  , savePage
  , saveQuick
  , saveGrid
  , pageBgs
  ) where

import Prelude

import Data.Array (all, length, mapMaybe)
import Data.Int (fromString)
import Data.Maybe (fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Effect (Effect)
import Jelly.Dom (storeGet, storeSet)
import Jelly.AI.Neural (Memory)
import Jelly.Brains (loadBrain)
import Jelly.Music (Bgm, bgmCode, parseBgm)
import Jelly.Players (Seat, defaultSeat, parseSeat, seatCode)

type PageBg = String

type Settings =
  { hi :: Int
  , theme :: Int
  , randomTheme :: Boolean
  , players :: Int
  , seats :: Array Seat
  , bgm :: Bgm
  , volume :: Number
  , sfxVolume :: Number
  , page :: PageBg
  , brain :: Memory
  , quick :: Boolean
  , grid :: Boolean
  }

-- | Whole-page backgrounds, as named by the stylesheet's data-page rules.
pageBgs :: Array PageBg
pageBgs = [ "lemon", "strawberry", "soda", "melon", "sky", "candy", "gingham", "heart", "star", "flower", "clover", "wave", "rainbow", "note", "scale" ]

load :: Effect Settings
load = do
  hi <- storeGet "jelly-hi" "0"
  theme <- storeGet "jelly-bg" "0"
  bgMode <- storeGet "jelly-bgmode" "fixed"
  n <- storeGet "jelly-n" "1"
  seats <- storeGet "jelly-slots2" ""
  bgm <- storeGet "jelly-bgm" "seq"
  vol <- storeGet "jelly-vol" "0.6"
  sfxVol <- storeGet "jelly-sfxvol" "1"
  page <- storeGet "jelly-page" "lemon"
  brain <- loadBrain
  quick <- storeGet "jelly-quick" "0"
  grid <- storeGet "jelly-grid" "1"
  let
    codes = split (Pattern ",") seats
    parsed = mapMaybe parseSeat codes
  pure
    { hi: fromMaybe 0 (fromString hi)
    , theme: fromMaybe 0 (fromString theme)
    , randomTheme: bgMode == "rand"
    , players: max 1 (min 4 (fromMaybe 1 (fromString n)))
    , seats: if length codes == 4 && length parsed == 4 then parsed else map defaultSeat [ 0, 1, 2, 3 ]
    , bgm: parseBgm bgm
    , volume: fromMaybe 0.6 (Number.fromString vol)
    , sfxVolume: fromMaybe 1.0 (Number.fromString sfxVol)
    , page: if all (_ /= page) pageBgs then "lemon" else page
    , brain
    , quick: quick == "1"
    , grid: grid == "1"
    }

saveHi :: Int -> Effect Unit
saveHi = storeSet "jelly-hi" <<< show

saveTheme :: Int -> Effect Unit
saveTheme t = do
  storeSet "jelly-bg" (show t)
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

saveQuick :: Boolean -> Effect Unit
saveQuick q = storeSet "jelly-quick" (if q then "1" else "0")

saveGrid :: Boolean -> Effect Unit
saveGrid q = storeSet "jelly-grid" (if q then "1" else "0")

savePage :: PageBg -> Effect Unit
savePage = storeSet "jelly-page"
