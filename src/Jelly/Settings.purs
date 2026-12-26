-- | Choices remembered between visits (kept in the browser's local storage).
-- |
-- | Each is a `Choice`: the key it is stored under, and how it is read from that text and
-- | written to it. Reading always gives something allowed: what is missing, no longer on offer
-- | or outside its limits (`Jelly.Config`) becomes the usual value or the nearest limit.
-- | `load` reads them all when the page opens, and `save` writes one when it changes. The
-- | neural CPU's weights themselves are kept separately (`Jelly.Brains`).
module Jelly.Settings
  ( Choices, Settings, load
  , Choice, get, save, saveTheme, randomTile
  , hiChoice, playersChoice, seatsChoice, weightsChoice, seatSetsChoice, minChainChoice
  , randomThemeChoice, pageChoice, gridChoice
  , popChoice, dropChoice, quickChoice, waitChoice, thinkChoice, chainsChoice, alarmChoice
  , stylesChoice, currentStylesChoice, hasStyles, slotChoice, slotNameChoice, Knob, Kind(..), knobs
  , bgmChoice, volumeChoice, sfxVolumeChoice
  ) where

import Prelude

import Data.Array (find, foldl, length, mapMaybe, mapWithIndex, zipWith, (!!), (..))
import Data.Tuple (Tuple(..))
import Data.Int (fromString, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as Number
import Data.Number.Format (toString)
import Data.String (Pattern(..), joinWith, split, take, trim)
import Effect (Effect)
import Jelly.AI (Memory)
import Jelly.Backgrounds (names)
import Jelly.Brains (loadBrain)
import Jelly.Config (Range, Traits, alarmAt, alarmRange, cpuSlotNameMax, cpuSlots, defaultSfxVolume, defaultVolume, fallMs, fallRange, maxMinChain, maxPlayers, noMinChain, ordinaryTraits, popMs, popRange, thinkBest, thinkLight, traitRanges, volumeRange, waitRange)
import Jelly.Dom (flagText, isFlagOn, storeGet, storeSet)
import Jelly.Look (tiles)
import Jelly.Music (Bgm, bgmCode, parseBgm)
import Jelly.Players (Seat, defaultSeat, parseSeat, seatCode)
import Jelly.Text as T

-- | What the running game goes by (`Jelly.App` adds its own state to these).
type Choices r =
  ( hi :: Int -- the high score
  , players :: Int
  , seats :: Array Seat -- all four, even when fewer play
  , weights :: Array (Maybe Int) -- the saved weights chosen for each seat's neural CPU (Nothing: those on the card)
  , seatSets :: Array (Maybe Int) -- the kept set of settings that each seat's ordinary CPU plays by (Nothing: those in use)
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
  , chains :: Boolean -- the tactics CPU goes for long chains rather than only for the win
  , alarm :: Int -- announced garbage that makes a holding CPU pop what it can
  , styles :: Array Traits -- how the ordinary CPUs play, in the order of their levels
  , styleSlot :: Int -- which of the kept sets of settings `styles` is (from 0)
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
  weights <- get weightsChoice
  seatSets <- get seatSetsChoice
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
  chains <- get chainsChoice
  alarm <- get alarmChoice
  styleSlot <- get slotChoice
  -- the settings in use are kept apart from the sets; before there were any, the set
  -- then chosen was in use
  keptNow <- storeGet currentStylesChoice.key ""
  styles <- get (if keptNow == "" then stylesChoice styleSlot else currentStylesChoice)
  when (keptNow == "") $ save currentStylesChoice styles
  bgm <- get bgmChoice
  volume <- get volumeChoice
  sfxVolume <- get sfxVolumeChoice
  brain <- loadBrain
  pure
    { choices: { hi, players, seats, weights, seatSets, minChain, theme, randomTheme, page, grid, pop, drop, quick, wait, think, chains, alarm, styles, styleSlot }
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

amount :: String -> Range -> Number -> Choice Number
amount key range start = { key, read: within range <<< fromMaybe start <<< Number.fromString, write: show }

within :: Range -> Number -> Number
within range = max range.lo <<< min range.hi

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

-- | The numbers of the weights (`Jelly.Brains`), comma-separated, with nothing where none are
-- | chosen.
weightsChoice :: Choice (Array (Maybe Int))
weightsChoice = perSeat "jelly-seatnn"

-- | The numbers of the kept sets of settings (from 0), in the same way.
seatSetsChoice :: Choice (Array (Maybe Int))
seatSetsChoice = perSeat "jelly-seatcpu"

perSeat :: String -> Choice (Array (Maybe Int))
perSeat key = { key, read, write: joinWith "," <<< map (maybe "" show) }
  where
  read s = let ids = split (Pattern ",") s in map (\i -> ids !! i >>= fromString) (0 .. (maxPlayers - 1))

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
popChoice = amount "jelly-pop" popRange popMs

dropChoice :: Choice Number
dropChoice = amount "jelly-drop" fallRange fallMs

quickChoice :: Choice Boolean
quickChoice = switch "jelly-quick" false

waitChoice :: Choice Number
waitChoice = amount "jelly-wait" waitRange 0.0

thinkChoice :: Choice Int
thinkChoice = whole "jelly-think" thinkLight thinkBest thinkLight

chainsChoice :: Choice Boolean
chainsChoice = switch "jelly-chains" true

alarmChoice :: Choice Int
alarmChoice = whole "jelly-alarm" (round alarmRange.lo) (round alarmRange.hi) alarmAt

bgmChoice :: Choice Bgm
bgmChoice = { key: "jelly-bgm", read: parseBgm, write: bgmCode }

volumeChoice :: Choice Number
volumeChoice = amount "jelly-vol" volumeRange defaultVolume

sfxVolumeChoice :: Choice Number
sfxVolumeChoice = amount "jelly-sfxvol" volumeRange defaultSfxVolume

-- ---- how the ordinary CPUs play ----

-- | How a knob is set: with a slider, with a button for each choice, or with a slider that
-- | can also be switched off altogether (to the value given).
data Kind = Slide | Pick (Array (Tuple String Number)) | Optional Number

derive instance eqKind :: Eq Kind

-- | One of the things that can be set about them, a slider each: the name it is stored under,
-- | its words (`Jelly.Text`), what the slider offers (`Jelly.Config`), where it is kept in
-- | `Traits`, and how its value is shown.
type Knob =
  { kind :: Kind
  , code :: String
  , words :: T.Words
  , range :: Range
  , get :: Traits -> Number
  , set :: Number -> Traits -> Traits
  , say :: Number -> String
  }

knobs :: Array Knob
knobs =
  [ { kind: Slide, code: "delay", words: T.traits.delay, range: traitRanges.delay, get: _.delay, set: \x -> _ { delay = x }, say: millis }
  , { kind: Slide, code: "step", words: T.traits.stepMs, range: traitRanges.stepMs, get: _.stepMs, set: \x -> _ { stepMs = x }, say: millis }
  , { kind: Slide, code: "drop", words: T.traits.drop, range: traitRanges.drop, get: toNumber <<< _.drop, set: \x -> _ { drop = round x }, say: T.dropStyle <<< round }
  , { kind: Pick [ Tuple T.tacticsOn 1.0, Tuple T.tacticsOff 0.0 ], code: "tactics", words: T.traits.tactics, range: traitRanges.tactics, get: toNumber <<< _.tactics, set: \x -> _ { tactics = round x }, say: T.tacticsStyle <<< round }
  , { kind: Slide, code: "noise", words: T.traits.noise, range: traitRanges.noise, get: _.noise, set: \x -> _ { noise = x }, say: show <<< round }
  , { kind: Slide, code: "aim", words: T.traits.aim, range: traitRanges.aim, get: toNumber <<< _.aim, set: \x -> _ { aim = round x }, say: T.aimAt <<< round }
  , { kind: Optional 0.0, code: "links", words: T.traits.links, range: traitRanges.links, get: _.links, set: \x -> _ { links = x }, say: percent }
  , { kind: Optional 0.0, code: "low", words: T.traits.low, range: traitRanges.low, get: _.low, set: \x -> _ { low = x }, say: percent }
  , { kind: Optional 0.0, code: "danger", words: T.traits.danger, range: traitRanges.danger, get: toNumber <<< _.danger, set: \x -> _ { danger = round x }, say: T.rowsHigh <<< round }
  , { kind: Pick (mapWithIndex (\i name -> Tuple name (toNumber i)) T.depths), code: "depth", words: T.traits.depth, range: traitRanges.depth, get: toNumber <<< _.depth, set: \x -> _ { depth = round x }, say: show <<< round }
  , { kind: Slide, code: "nchain", words: T.traits.nextChain, range: traitRanges.nextChain, get: _.nextChain, set: \x -> _ { nextChain = x }, say: percent }
  , { kind: Slide, code: "nlinks", words: T.traits.nextLinks, range: traitRanges.nextLinks, get: _.nextLinks, set: \x -> _ { nextLinks = x }, say: percent }
  , { kind: Slide, code: "nlow", words: T.traits.nextLow, range: traitRanges.nextLow, get: _.nextLow, set: \x -> _ { nextLow = x }, say: percent }
  ]
  where
  millis = T.millis <<< round
  percent x = T.percent (round (x * 100.0))

-- | Which of the kept sets is chosen (to be saved to or called up), and their names.
slotChoice :: Choice Int
slotChoice = whole "jelly-cpus-slot" 0 (cpuSlots - 1) 0

slotNameChoice :: Int -> Choice String
slotNameChoice slot =
  { key: "jelly-cpus-name-" <> show (slot + 1)
  , read: \s -> if trim s == "" then T.cpuSlotName (slot + 1) else take cpuSlotNameMax (trim s)
  , write: identity
  }

-- | How they play now.
currentStylesChoice :: Choice (Array Traits)
currentStylesChoice = (stylesChoice 0) { key = "jelly-cpus-now" }

-- | Whether anything has been saved to a set.
hasStyles :: Int -> Effect Boolean
hasStyles slot = (_ /= "") <$> storeGet (stylesChoice slot).key ""

-- | A set of how each of them plays. Only what is not as usual is stored, by name ("delay:300,aim:5"),
-- | with a semicolon between the strengths; so a name no longer known does no harm.
stylesChoice :: Int -> Choice (Array Traits)
stylesChoice slot = { key: if slot == 0 then "jelly-cpus" else "jelly-cpus-" <> show (slot + 1), read, write }
  where
  read s =
    let parts = split (Pattern ";") s
    in mapWithIndex (\i usual -> foldl change usual (split (Pattern ",") (fromMaybe "" (parts !! i)))) ordinaryTraits
  change tr item = fromMaybe tr case split (Pattern ":") item of
    -- "next" was one strength for all that the next pair could do
    [ "next", value ] -> Number.fromString value <#> \x ->
      if x <= 0.0 then tr { depth = 0 }
      else
        let y = within traitRanges.nextChain x
        in tr { depth = 1, nextChain = y, nextLinks = y, nextLow = y }
    [ code, value ] -> do
      knob <- find (\k -> k.code == code) knobs
      x <- Number.fromString value
      pure (knob.set (if knob.kind == Optional x then x else within knob.range x) tr)
    _ -> Nothing
  write = joinWith ";" <<< zipWith (\usual tr -> joinWith "," (mapMaybe (changed usual tr) knobs)) ordinaryTraits
  changed usual tr knob
    | knob.get tr == knob.get usual = Nothing
    | otherwise = Just (knob.code <> ":" <> toString (knob.get tr))
