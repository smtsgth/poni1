-- | Storage layout, all in the browser's local storage:
-- |   jelly-nn-ids          the brain numbers, comma-separated
-- |   jelly-nn-<id>         the network, as base64 text of a safetensors file
-- |   jelly-nn-name-<id>    its name
-- |   jelly-nn-cur          the number of the brain in use
-- |   jelly-nnlearn         "1" if play teaches the brain (one setting for all brains; off
-- |                         unless chosen, as play weakens trained weights)
-- |   jelly-nnlearn-reset   "1" once the setting saved by earlier versions (on by itself)
-- |                         has been turned off
-- |   jelly-builtin         "1" once the built-in weights have been made the brain in use
-- | Older versions stored the network as JSON or as one line of numbers; `loadSlot` still
-- | reads those. Networks read from a file with fewer inputs are widened (`Net.widen`).
-- |
-- | Brain number 0 is built into the app (`Jelly.Preset`): it is not stored, and it is never
-- | changed (play does not teach it; training and copying work on a copy).
-- |
-- | Neural CPU weights kept in the browser: any number of saved brains, one of
-- | them in use. Each brain has a number, a name, its games and its network.
module Jelly.Brains
  ( Slot
  , slots
  , loadBrain
  , openBrain
  , loadSlot
  , saveSlot
  , deleteSlot
  , setCurrent
  , newBrain
  , builtinId
  , learnSetting
  , saveLearn
  , brainsList
  , fromFile
  , brainLabel
  , defaultName
  ) where

import Prelude

import Data.Array (cons, filter, find, head, mapMaybe, sort)
import Data.Foldable (maximum)
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), contains, joinWith, split)
import Data.String.CodeUnits (take)
import Data.Traversable (for)
import Effect (Effect)
import Jelly.AI.Features (nFeatures)
import Jelly.AI.Neural (Memory, newNet)
import FFI.Files as F
import Jelly.Dom (flagText, isFlagOn, storeGet, storeSet)
import Jelly.Net as Net
import Jelly.Preset as Preset

-- | What the list of saved brains shows.
type Slot = { id :: Int, name :: String, games :: Int }

-- | Where the list of brain numbers, the number in use and the other settings are stored.
idsKey :: String
idsKey = "jelly-nn-ids"

currentKey :: String
currentKey = "jelly-nn-cur"

learnKey :: String
learnKey = "jelly-nnlearn"

learnResetKey :: String
learnResetKey = "jelly-nnlearn-reset"

builtinKey :: String
builtinKey = "jelly-builtin"

-- | The one brain of the earliest versions.
oldNetKey :: String
oldNetKey = "jelly-nn"

slotKey :: Int -> String
slotKey id = "jelly-nn-" <> show id

nameKey :: Int -> String
nameKey id = "jelly-nn-name-" <> show id

-- | The number of the built-in brain; the numbers of stored brains start at 1.
builtinId :: Int
builtinId = 0

firstId :: Int
firstId = 1

-- | What a brain with no name of its own is called (followed by its number).
brainLabel :: String
brainLabel = "ニューラル"

defaultName :: Int -> String
defaultName id = brainLabel <> show id

-- | A brain's random starting weights are seeded with this plus its number.
netSeed :: Int
netSeed = 2024

-- | The built-in brain's name, games and network.
builtin :: Maybe { name :: String, games :: Int, net :: Net.Net }
builtin = map (\b -> { name: Preset.name, games: Preset.games, net: Net.widen nFeatures (netOf b) }) (head (F.parseBase64 Preset.weights))

-- | A brain that has learned nothing yet.
newBrain :: Int -> String -> Memory
newBrain id name = { id, name, net: newNet (netSeed + id), games: 0, learn: false }

-- | The saved brain numbers, in order.
ids :: Effect (Array Int)
ids = (sort <<< mapMaybe fromString <<< split (Pattern ",")) <$> storeGet idsKey ""

-- | Store the list of brain numbers.
writeIds :: Array Int -> Effect Unit
writeIds = storeSet idsKey <<< joinWith "," <<< map show

-- | Name, games and network of a brain: the built-in one, or one kept in storage.
loadSlot :: Int -> Effect (Maybe { name :: String, games :: Int, net :: Net.Net })
loadSlot id = if id == builtinId then pure builtin else loadStored id

-- | A brain kept in storage.
loadStored :: Int -> Effect (Maybe { name :: String, games :: Int, net :: Net.Net })
loadStored id = do
  name <- storeGet (nameKey id) ""
  raw <- storeGet (slotKey id) ""
  let
    called n = if n == "" then defaultName id else n
  pure
    if take 1 raw == "{" then
      -- the form before safetensors: a JSON text
      map (\b -> { name: called b.name, games: b.games, net: Net.widen nFeatures (netOf b) }) (head (F.parseBrains raw))
    else if not (contains (Pattern ";") raw) then
      -- the current form: base64 text of a safetensors file
      map (\b -> { name: called b.name, games: b.games, net: Net.widen nFeatures (netOf b) }) (head (F.parseBase64 raw))
    else case split (Pattern ";") raw of
      -- the form of earlier versions: games, then the numbers in one line
      [ games, text ] | Just net <- Net.fromText text -> Just { name: called name, games: fromMaybe 0 (fromString games), net: Net.widen nFeatures net }
      _ -> Nothing

-- | All brains, the built-in one first, then the stored ones by number.
slots :: Effect (Array Slot)
slots = do
  is <- ids
  found <- for (cons builtinId is) \id -> map (\s -> { id, name: s.name, games: s.games }) <$> loadSlot id
  pure (mapMaybe identity found)

-- | Keep a brain, adding it to the list if it is new. The built-in brain is not stored.
saveSlot :: Memory -> Effect Unit
saveSlot m = when (m.id /= builtinId) do
  storeSet (slotKey m.id) (F.brainBase64 m)
  is <- ids
  when (find (_ == m.id) is == Nothing) (writeIds (is <> [ m.id ]))

-- | Forget a stored brain (its number leaves the list and the network is emptied).
deleteSlot :: Int -> Effect Unit
deleteSlot id = when (id /= builtinId) do
  is <- ids
  writeIds (filter (_ /= id) is)
  storeSet (slotKey id) ""

-- | Which brain is in use.
setCurrent :: Int -> Effect Unit
setCurrent = storeSet currentKey <<< show

-- | Whether play teaches the brain in use (one setting for all brains; the built-in one is
-- | never taught).
learnSetting :: Effect Boolean
learnSetting = isFlagOn <$> storeGet learnKey (flagText false)

-- | Change that setting.
saveLearn :: Boolean -> Effect Unit
saveLearn = storeSet learnKey <<< flagText

-- | A brain as it is put to use.
openBrain :: Int -> Effect (Maybe Memory)
openBrain id = do
  learn <- learnSetting
  found <- loadSlot id
  pure (map (\s -> { id, name: s.name, net: s.net, games: s.games, learn: learn && id /= builtinId }) found)

-- | The brain in use. The single brain of earlier versions becomes brain 1. The first time
-- | the built-in brain is there, it becomes the one in use (the others stay in the list).
loadBrain :: Effect Memory
loadBrain = do
  old <- storeGet oldNetKey ""
  is <- ids
  when (is == [] && old /= "") do
    storeSet (slotKey firstId) old
    storeSet (nameKey firstId) (defaultName firstId)
    writeIds [ firstId ]
  seen <- storeGet builtinKey ""
  when (seen == "") do
    storeSet builtinKey (flagText true)
    setCurrent builtinId
  -- earlier versions saved "1" without being asked: turn it off once
  reset <- storeGet learnResetKey ""
  when (reset == "") do
    storeSet learnResetKey (flagText true)
    saveLearn false
  cur <- fromMaybe builtinId <<< fromString <$> storeGet currentKey (show builtinId)
  all' <- ids
  let pick = if cur == builtinId || find (_ == cur) all' /= Nothing then cur else fromMaybe builtinId (maximum all')
  loaded <- openBrain pick
  learn <- learnSetting
  pure (fromMaybe ((newBrain firstId (defaultName firstId)) { learn = learn }) loaded)

-- | The network inside a parsed file entry.
netOf :: F.Raw -> Net.Net
netOf b = { inp: b.inp, hid: b.hid, w1: b.w1, b1: b.b1, w2: b.w2, b2: b.b2 }

-- | Every saved brain, for a file.
brainsList :: Effect (Array { name :: String, games :: Int, net :: Net.Net })
brainsList = do
  is <- ids
  found <- for is loadSlot
  pure (mapMaybe identity found)

-- | The brains read from a file, ready to be saved under new numbers. Networks
-- | with fewer inputs than this game uses are widened; ones with more are left out.
fromFile :: Array F.Raw -> Array { name :: String, games :: Int, net :: Net.Net }
fromFile raws = map (\b -> { name: b.name, games: b.games, net: Net.widen nFeatures (netOf b) }) (filter (\b -> b.inp <= nFeatures) raws)
