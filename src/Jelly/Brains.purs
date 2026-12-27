-- | The neural CPU's weights ("brains") kept in the browser: any number of them, each with a
-- | number, a name, its games and its network, and one of them in use.
-- |
-- | Brain number 0 is built into the app (`Jelly.Preset`): it is not stored, and it is never
-- | changed (play does not teach it; training and copying work on a copy).
-- |
-- | What is kept in the browser's local storage:
-- |   jelly-nn-ids          the brain numbers, comma-separated
-- |   jelly-nn-<id>         the brain, as base64 text of a safetensors file
-- |   jelly-nn-name-<id>    its name, as earlier versions kept it
-- |   jelly-nn-cur          the number of the brain in use
-- |   jelly-nnlearn         "1" if play teaches the brain (one setting for all brains; off
-- |                         unless chosen, as play weakens trained weights)
-- |   jelly-nnlearn-reset   "1" once the setting saved by earlier versions (on by itself)
-- |                         has been turned off
-- |   jelly-builtin         "1" once the built-in weights have been made the brain in use
-- | Older versions stored the network as JSON or as one line of numbers; `loadStored` still
-- | reads those. Networks with fewer inputs than this game uses are widened (`Net.widen`).
module Jelly.Brains
  ( Slot, slots, brainsList
  , builtinId, nextId, defaultName, newBrain, fromFile
  , loadBrain, openBrain, saveSlot, deleteSlot, rereadSlots, setCurrent
  , learnSetting, saveLearn
  ) where

import Prelude

import Data.Array (catMaybes, cons, elem, filter, head, mapMaybe, sort)
import Data.Foldable (maximum)
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits (take)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import FFI.Files as F
import Jelly.AI (Memory, newNet)
import Jelly.Config (brainNameMax)
import Jelly.Dom (flagText, isFlagOn, storeGet, storeSet)
import Jelly.Net as Net
import Jelly.Preset as Preset
import Jelly.Sim (nFeatures)
import Jelly.Text as T

-- | What the list of saved brains shows.
type Slot = { id :: Int, name :: String, games :: Int }

-- | Where the list of brain numbers, the number in use and the other settings are stored.
idsKey :: String
idsKey = "jelly-nn-ids"

-- | The number of the brain in use.
currentKey :: String
currentKey = "jelly-nn-cur"

-- | Whether play teaches the brain in use.
learnKey :: String
learnKey = "jelly-nnlearn"

-- | Set once the setting that earlier versions switched on by themselves has been undone.
learnResetKey :: String
learnResetKey = "jelly-nnlearn-reset"

-- | Set once the built-in brain has been made the one in use.
builtinKey :: String
builtinKey = "jelly-builtin"

-- | The one brain of the earliest versions.
oldNetKey :: String
oldNetKey = "jelly-nn"

-- | A brain itself: its network and games.
slotKey :: Int -> String
slotKey id = "jelly-nn-" <> show id

-- | A brain's name, as earlier versions kept it apart.
nameKey :: Int -> String
nameKey id = "jelly-nn-name-" <> show id

-- | The number of the built-in brain; the numbers of stored brains start at 1.
builtinId :: Int
builtinId = 0

-- | The number of the first stored brain.
firstId :: Int
firstId = 1

-- | What a new brain is called until the player names it.
defaultName :: Int -> String
defaultName id = T.newWeights <> show id

-- | A brain's random starting weights are seeded with this plus its number.
netSeed :: Int
netSeed = 2024

-- | A brain that was read, made fit for this game: its network widened, its name cut short.
fit :: F.Brain -> F.Brain
fit b = b { name = take brainNameMax b.name, net = Net.widen nFeatures b.net }

-- | The built-in brain.
builtin :: Maybe F.Brain
builtin = map (\b -> (fit b) { name = T.builtinWeights, games = Preset.games }) (head (F.parseBase64 Preset.weights))

-- | A brain that has learned nothing yet.
newBrain :: Int -> String -> Memory
newBrain id name = { id, name, net: newNet (netSeed + id), games: 0, learn: false }

-- | The saved brain numbers, in order.
ids :: Effect (Array Int)
ids = (sort <<< mapMaybe fromString <<< split (Pattern ",")) <$> storeGet idsKey ""

-- | Store the list of brain numbers.
writeIds :: Array Int -> Effect Unit
writeIds = storeSet idsKey <<< joinWith "," <<< map show

-- | A number no brain has yet.
nextId :: Effect Int
nextId = maybe firstId (_ + 1) <<< maximum <$> ids

-- | A brain by its number: the built-in one, or one kept in storage.
loadSlot :: Int -> Effect (Maybe F.Brain)
loadSlot id = if id == builtinId then pure builtin else loadStored id

-- | A brain kept in storage. Its text is base64 of a safetensors file; earlier versions kept
-- | JSON, and before that "games;numbers".
loadStored :: Int -> Effect (Maybe F.Brain)
loadStored id = do
  name <- storeGet (nameKey id) ""
  raw <- storeGet (slotKey id) ""
  let
    found
      | take 1 raw == "{" = head (F.parseBrains raw)
      | otherwise = case split (Pattern ";") raw of
          [ _ ] -> head (F.parseBase64 raw)
          [ games, text ] -> map (\net -> { name, games: fromMaybe 0 (fromString games), net }) (Net.fromText text)
          _ -> Nothing
    named b = if b.name == "" then b { name = defaultName id } else b
  pure (map (named <<< fit) found)

-- | All brains, the built-in one first, then the stored ones by number. The page looks at them
-- | every frame, and each has a whole network to read, so the list is remembered until a brain
-- | is stored or deleted (`listed`).
slots :: Effect (Array Slot)
slots = Ref.read listed >>= case _ of
  Just list -> pure list
  Nothing -> do
    is <- ids
    found <- for (cons builtinId is) \id -> map (\s -> { id, name: s.name, games: s.games }) <$> loadSlot id
    let list = catMaybes found
    Ref.write (Just list) listed
    pure list

-- | That list, while it holds.
listed :: Ref (Maybe (Array Slot))
listed = unsafePerformEffect (Ref.new Nothing)

-- | What is stored has changed, here or in another tab: read it again when next asked.
rereadSlots :: Effect Unit
rereadSlots = Ref.write Nothing listed

-- | Keep a brain, adding it to the list if it is new. The built-in brain is not stored.
saveSlot :: Memory -> Effect Unit
saveSlot m = when (m.id /= builtinId) do
  storeSet (slotKey m.id) (F.brainBase64 m)
  is <- ids
  unless (elem m.id is) (writeIds (is <> [ m.id ]))
  rereadSlots

-- | Forget a stored brain (its number leaves the list and the network is emptied).
deleteSlot :: Int -> Effect Unit
deleteSlot id = when (id /= builtinId) do
  is <- ids
  writeIds (filter (_ /= id) is)
  storeSet (slotKey id) ""
  rereadSlots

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

-- | Bring what earlier versions stored up to date. Their single brain becomes brain 1. The first
-- | time the built-in brain is there, it becomes the one in use (the others stay in the list).
-- | And they saved "1" for learning without being asked: that is turned off once.
migrate :: Effect Unit
migrate = do
  old <- storeGet oldNetKey ""
  is <- ids
  when (is == [] && old /= "") do
    storeSet (slotKey firstId) old
    storeSet (nameKey firstId) (defaultName firstId)
    writeIds [ firstId ]
  once builtinKey (setCurrent builtinId)
  once learnResetKey (saveLearn false)
  where
  -- what has been done is remembered under `key`
  once key act = do
    done <- storeGet key ""
    when (done == "") (storeSet key (flagText true) *> act)

-- | The brain in use.
loadBrain :: Effect Memory
loadBrain = do
  migrate
  cur <- fromMaybe builtinId <<< fromString <$> storeGet currentKey (show builtinId)
  is <- ids
  let pick = if cur == builtinId || elem cur is then cur else fromMaybe builtinId (maximum is)
  loaded <- openBrain pick
  learn <- learnSetting
  pure (fromMaybe ((newBrain firstId (defaultName firstId)) { learn = learn }) loaded)

-- | Every saved brain, for a file.
brainsList :: Effect (Array F.Brain)
brainsList = do
  is <- ids
  catMaybes <$> for is loadSlot

-- | The brains read from a file, ready to be saved under new numbers. Ones whose network has
-- | more inputs than this game uses are left out.
fromFile :: Array F.Brain -> Array F.Brain
fromFile = map fit <<< filter (\b -> b.net.inp <= nFeatures)
