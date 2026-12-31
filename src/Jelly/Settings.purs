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
  , popChoice, dropChoice, quickChoice, waitChoice, thinkChoice, thinkKeptChoice, styleChoice, rivalsChoice, rivalCountChoice, alarmChoice
  , stylesChoice, currentStylesChoice, hasStyles, savedSets, slotChoice, slotNameChoice, Knob, Kind(..), knobs
  , atOnceChoice, bgmChoice, volumeChoice, sfxVolumeChoice, sharedKeys
  ) where

import Prelude

import Data.Foldable (for_)
import Data.Array (filterA, find, foldl, length, mapMaybe, mapWithIndex, zipWith, (!!), (..))
import Data.Tuple (Tuple(..))
import Data.Int (fromString, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as Number
import Data.Number.Format (toString)
import Data.String (Pattern(..), joinWith, split, take, trim)
import Data.Traversable (for)
import Effect (Effect)
import Jelly.AI (Memory)
import Jelly.Backgrounds (names)
import Jelly.Brains (loadBrain)
import Jelly.Config (Range, Traits, alarmAt, alarmRange, cpuSlotNameMax, cpuSlots, defaultSfxVolume, defaultVolume, fallMs, fallRange, maxMinChain, maxPlayers, maxWorkers, noMinChain, ordinaryTraits, popMs, popRange, styleSteps, thinkBest, thinkDeep, thinkLight, usualLooks, traitRanges, volumeRange, waitRange, rivalSlotsMax)
import Jelly.Dom (flagText, isFlagOn, storeGet, storeRemove, storeSet)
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
  , style :: Int -- what the tactics CPU plays for, 0 (the win) to `styleSteps` (long chains)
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

-- | Store under its new name what stands under an old one, if nothing does yet.
renew :: forall a. Choice a -> String -> (String -> Maybe a) -> Effect Unit
renew choice old value = do
  now <- storeGet choice.key ""
  was <- storeGet old ""
  when (now == "" && was /= "") $ for_ (value was) (save choice)
  -- (gone for good, so that it cannot come back over settings received later)
  storeRemove old

-- | Read every choice, and the brain in use. What was never chosen, or cannot be read, is as at
-- | first.
load :: Effect Settings
load = do
  -- (each into a variable of the name it has in `Choices`)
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
  -- (what earlier versions stored, under other names and on coarser scales)
  renew thinkChoice "think" \old -> [ thinkLight, 4, 6, thinkBest ] !! fromMaybe 0 (fromString old)
  renew styleChoice "chains" \old -> Just (if isFlagOn old then styleSteps else 0)
  think <- get thinkChoice
  style <- get styleChoice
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
    { choices: { hi, players, seats, weights, seatSets, minChain, theme, randomTheme, page, grid, pop, drop, quick, wait, think, style, alarm, styles, styleSlot }
    , bgm, volume, sfxVolume, brain
    }

-- ---- kinds of choices ----

-- | `read` is given an empty text when nothing is stored.
type Choice a = { key :: String, read :: String -> a, write :: a -> String }

-- | Read a choice.
get :: forall a. Choice a -> Effect a
get c = c.read <$> storeGet c.key ""

-- | Store a choice.
save :: forall a. Choice a -> a -> Effect Unit
save c = storeSet c.key <<< c.write

-- | A number between two limits, and what it is at first.
whole :: String -> Int -> Int -> Int -> Choice Int
whole key lo hi start = { key, read: max lo <<< min hi <<< fromMaybe start <<< fromString, write: show }

-- | The same for a number that need not be whole.
amount :: String -> Range -> Number -> Choice Number
amount key range start = { key, read: within range <<< fromMaybe start <<< Number.fromString, write: show }

-- | Bring a number inside the limits of a slider.
within :: Range -> Number -> Number
within range = max range.lo <<< min range.hi

-- | On or off, and which it is at first.
switch :: String -> Boolean -> Choice Boolean
switch key start = { key, read: \s -> if s == "" then start else isFlagOn s, write: flagText }

-- | A place in a list of `n` things: the first one if the list has become shorter since.
place :: String -> Int -> Choice Int
place key n = { key, read: \s -> let i = fromMaybe 0 (fromString s) in if i >= 0 && i < n then i else 0, write: show }

-- ---- the choices ----

-- | The high score of playing alone.
hiChoice :: Choice Int
hiChoice = whole "hi" 0 top 0

-- | How many boards a game has.
playersChoice :: Choice Int
playersChoice = whole "n" 1 maxPlayers 1

-- | The seat codes, comma-separated.
seatsChoice :: Choice (Array Seat)
seatsChoice = { key: "slots2", read, write: joinWith "," <<< map seatCode }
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
weightsChoice = perSeat "seatnn"

-- | The numbers of the kept sets of settings (from 0), in the same way.
seatSetsChoice :: Choice (Array (Maybe Int))
seatSetsChoice = perSeat "seatcpu"

-- | A number, or none, for each of the four seats.
perSeat :: String -> Choice (Array (Maybe Int))
perSeat key = { key, read, write: joinWith "," <<< map (maybe "" show) }
  where
  read s = let ids = split (Pattern ",") s in map (\i -> ids !! i >>= fromString) (0 .. (maxPlayers - 1))

-- | 連鎖縛り, off at first.
minChainChoice :: Choice Int
minChainChoice = whole "minchain" noMinChain maxMinChain noMinChain

-- | The board's pattern, by its place in the menu.
themeChoice :: Choice Int
themeChoice = place "tile" (length tiles)

-- | Whether the board's pattern stays or changes with every game.
randomThemeChoice :: Choice Boolean
randomThemeChoice = { key: "bgmode", read: (_ == randomTile), write: if _ then randomTile else fixedTile }

-- | How "stays" is written.
fixedTile :: String
fixedTile = "fixed"

-- | How "changes with every game" is written, in storage and in the menu.
randomTile :: String
randomTile = "rand"

-- | Choose one board pattern, for good.
saveTheme :: Int -> Effect Unit
saveTheme t = save themeChoice t *> save randomThemeChoice false

-- | The page's picture, by its place in the menu.
pageChoice :: Choice Int
pageChoice = place "pagebg" (length names)

-- | Dots on the board.
gridChoice :: Choice Boolean
gridChoice = switch "grid" true

-- | How long cleared jellies take to vanish.
popChoice :: Choice Number
popChoice = amount "pop" popRange popMs

-- | How long settling jellies take to fall a row.
dropChoice :: Choice Number
dropChoice = amount "drop" fallRange fallMs

-- | CPUs without any pause.
quickChoice :: Choice Boolean
quickChoice = switch "quick" false

-- | The extra pause of CPUs.
waitChoice :: Choice Number
waitChoice = amount "wait" waitRange 0.0

-- | How hard the neural CPU thinks.
thinkChoice :: Choice Int
thinkChoice = whole "looks" thinkLight thinkDeep thinkLight

-- | Where the slider for it stands, to go back to when the button for the strongest is let go.
thinkKeptChoice :: Choice Int
thinkKeptChoice = whole "looks-kept" thinkLight (thinkBest - 1) usualLooks

-- | What the tactics CPU plays for.
styleChoice :: Choice Int
styleChoice = whole "style" 0 styleSteps styleSteps

-- | Who practice is against, as the menus' values (not shared: weights' numbers differ from
-- | device to device).
rivalsChoice :: Choice (Array String)
rivalsChoice = { key: "rivals", read: split (Pattern ","), write: joinWith "," }

-- | How many slots of rivals are in use.
rivalCountChoice :: Choice Int
rivalCountChoice = whole "rivalcount" 1 rivalSlotsMax 1

-- | From how much announced garbage a CPU that holds chains back pops.
alarmChoice :: Choice Int
alarmChoice = whole "alarm" (round alarmRange.lo) (round alarmRange.hi) alarmAt

-- | How many practice games run side by side: `usual`, what suits the machine, until it is chosen.
atOnceChoice :: Int -> Choice Int
atOnceChoice usual = whole "atonce" 1 maxWorkers usual

-- | The music: all songs, one of them, or none.
bgmChoice :: Choice Bgm
bgmChoice = { key: "bgm", read: parseBgm, write: bgmCode }

-- | The volume of the music.
volumeChoice :: Choice Number
volumeChoice = amount "vol" volumeRange defaultVolume

-- | The volume of the sound effects.
sfxVolumeChoice :: Choice Number
sfxVolumeChoice = amount "sfxvol" volumeRange defaultSfxVolume

-- ---- what devices share ----

-- | Where the settings are stored, those that mean the same on every device. Left out are the
-- | high score (it goes with the records), what counts in this machine's numbers (the seats'
-- | weights) and what suits this machine (practice side by side).
sharedKeys :: Array String
sharedKeys =
  [ playersChoice.key, seatsChoice.key, seatSetsChoice.key, minChainChoice.key, popChoice.key
  , dropChoice.key, waitChoice.key, alarmChoice.key, gridChoice.key, thinkChoice.key, thinkKeptChoice.key, styleChoice.key
  , quickChoice.key, themeChoice.key, randomThemeChoice.key, pageChoice.key, bgmChoice.key
  , volumeChoice.key, sfxVolumeChoice.key, slotChoice.key, currentStylesChoice.key
  ]
    <> map (\n -> (stylesChoice n).key) (0 .. (cpuSlots - 1))
    <> map (\n -> (slotNameChoice n).key) (0 .. (cpuSlots - 1))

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

-- | All of them, in the order of the card.
knobs :: Array Knob
knobs =
  -- the time it takes
  [ number Slide "delay" T.traits.delay traitRanges.delay _.delay (_ { delay = _ }) millis
  , number Slide "step" T.traits.stepMs traitRanges.stepMs _.stepMs (_ { stepMs = _ }) millis
  , count Slide "drop" T.traits.drop traitRanges.drop _.drop (_ { drop = _ }) T.dropStyle
  , count onOff "tactics" T.traits.tactics traitRanges.tactics _.tactics (_ { tactics = _ }) T.tacticsStyle
  -- what it aims for, and what it minds
  , number Slide "noise" T.traits.noise traitRanges.noise _.noise (_ { noise = _ }) (show <<< round)
  , count Slide "aim" T.traits.aim traitRanges.aim _.aim (_ { aim = _ }) T.aimAt
  , number off "links" T.traits.links traitRanges.links _.links (_ { links = _ }) percent
  , number off "low" T.traits.low traitRanges.low _.low (_ { low = _ }) percent
  , count off "danger" T.traits.danger traitRanges.danger _.danger (_ { danger = _ }) T.rowsHigh
  -- the pairs ahead: how many, and how much each view of them counts
  , count depths "depth" T.traits.depth traitRanges.depth _.depth (_ { depth = _ }) show
  , number off "nchain" T.traits.nextChain traitRanges.nextChain _.nextChain (_ { nextChain = _ }) percent
  , number off "nlinks" T.traits.nextLinks traitRanges.nextLinks _.nextLinks (_ { nextLinks = _ }) percent
  , number off "nlow" T.traits.nextLow traitRanges.nextLow _.nextLow (_ { nextLow = _ }) percent
  ]
  where
  -- `from` and `into` read and change the trait, `say` writes its value beside the slider;
  -- `code` is its name in storage
  number kind code words range from into say = { kind, code, words, range, get: from, set: flip into, say }
  -- a setting that is a whole number
  count kind code words range from into say = number kind code words range
    (toNumber <<< from)
    (\t x -> into t (round x))
    (say <<< round)
  -- the kinds of knob: a slider with an "off" (stored as 0), two buttons, a button for each depth
  off = Optional 0.0
  onOff = Pick [ Tuple T.tacticsOn 1.0, Tuple T.tacticsOff 0.0 ]
  depths = Pick (mapWithIndex (\i name -> Tuple name (toNumber i)) T.depths)
  millis = T.millis <<< round
  percent x = T.percent (round (x * 100.0))

-- | Which of the kept sets is chosen (to be saved to or called up), and their names.
slotChoice :: Choice Int
slotChoice = whole "cpus-slot" 0 (cpuSlots - 1) 0

-- | The name of a set. An empty one goes back to the name it had at first.
slotNameChoice :: Int -> Choice String
slotNameChoice slot =
  { key: "cpus-name-" <> show (slot + 1)
  , read: \s -> if trim s == "" then T.cpuSlotName (slot + 1) else take cpuSlotNameMax (trim s)
  , write: identity
  }

-- | How they play now.
currentStylesChoice :: Choice (Array Traits)
currentStylesChoice = (stylesChoice 0) { key = "cpus-now" }

-- | Whether anything has been saved to a set.
hasStyles :: Int -> Effect Boolean
hasStyles slot = (_ /= "") <$> storeGet (stylesChoice slot).key ""

-- | The sets that have been saved to, with their names.
savedSets :: Effect (Array { set :: Int, name :: String })
savedSets = do
  sets <- filterA hasStyles (0 .. (cpuSlots - 1))
  for sets \set -> { set, name: _ } <$> get (slotNameChoice set)

-- | A set of how each of them plays. Only what is not as usual is stored, by name ("delay:300,aim:5"),
-- | with a semicolon between the strengths; so a name no longer known does no harm.
stylesChoice :: Int -> Choice (Array Traits)
stylesChoice slot = { key: if slot == 0 then "cpus" else "cpus-" <> show (slot + 1), read, write }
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
  -- one knob as text, if it is not as usual
  changed usual tr knob
    | knob.get tr == knob.get usual = Nothing
    | otherwise = Just (knob.code <> ":" <> toString (knob.get tr))
