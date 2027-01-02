-- | The neural CPU's weights ("brains") kept in the browser: any number of them, each with a
-- | number, a name, its games and its network, and one of them in use.
-- |
-- | Brain number 0 is built into the app (`Jelly.Preset`): it is not stored, and it is never
-- | changed (play does not teach it; training and copying work on a copy).
-- |
-- | What is kept in the browser's local storage (`Dom.storeSet` puts a prefix before each name):
-- |   nn-ids                the brain numbers, comma-separated
-- |   nn-<id>               the brain, as base64 text of a safetensors file
-- |   nn-name-<id>          its name, as earlier versions kept it
-- |   nn-cur                the number of the brain in use
-- |   nnlearn               "1" if play teaches the brain (one setting for all brains; off
-- |                         unless chosen, as play weakens trained weights)
-- |   nnlearn-reset         "1" once the setting saved by earlier versions (on by itself)
-- |                         has been turned off
-- |   builtin               "1" once the built-in weights have been made the brain in use
-- | Older versions stored the network as JSON or as one line of numbers; `loadStored` still
-- | reads those. Networks with fewer inputs than this game uses are widened (`Net.widen`), and
-- | the widened numbers of the brains loaded together are kept within `widenBudget`.
module Jelly.Brains
  ( Slot, slots, brainsList
  , builtinId, nextId, defaultName, newBrain, fromFile
  , loadBrain, openBrain, saveSlot, deleteSlot, rereadSlots, setCurrent
  , learnSetting, saveLearn, bestChainKey, bestSlotKey
  ) where

import Prelude

import Data.Array (any, catMaybes, cons, elem, filter, head, mapMaybe, nub, reverse, sort, uncons)
import Data.Foldable (for_, maximum)
import Data.Int (fromString, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String (Pattern(..), joinWith, split, stripPrefix)
import Data.String.CodeUnits (take)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import FFI.Files as F
import Jelly.AI (Memory, newNet)
import Jelly.Config (brainNameMax, netSeed)
import Jelly.Dom (flagText, isFlagOn, storeGet, storeKeys, storeRemove, storeSet)
import Jelly.Net as Net
import Jelly.Preset as Preset
import Jelly.Sim (nFeatures)
import Jelly.Text as T

-- | What the list of saved brains shows. A stored brain that cannot be used (its text is unreadable,
-- | refused by the checks of this game, or over the widened budget) is listed too, with `refused`:
-- | it can be deleted, but not put to use or taught.
type Slot = { id :: Int, name :: String, games :: Int, refused :: Boolean }

-- | Where the list of brain numbers, the number in use and the other settings are stored.
idsKey :: String
idsKey = "nn-ids"

-- | The number of the brain in use.
currentKey :: String
currentKey = "nn-cur"

-- | Whether play teaches the brain in use.
learnKey :: String
learnKey = "nnlearn"

-- | Set once the setting that earlier versions switched on by themselves has been undone.
learnResetKey :: String
learnResetKey = "nnlearn-reset"

-- | Set once the built-in brain has been made the one in use.
builtinKey :: String
builtinKey = "builtin"

-- | The one brain of the earliest versions.
oldNetKey :: String
oldNetKey = "nn"

-- | A brain itself: its network and games.
slotKey :: Int -> String
slotKey id = "nn-" <> show id

-- | A brain's name, as earlier versions kept it apart.
nameKey :: Int -> String
nameKey id = "nn-name-" <> show id

-- | The number of the built-in brain; the numbers of stored brains start at 1.
builtinId :: Int
builtinId = 0

-- | The number of the first stored brain.
firstId :: Int
firstId = 1

-- | What a new brain is called until the player names it.
defaultName :: Int -> String
defaultName id = T.newWeights <> show id

-- | A brain that was read, made fit for this game: its network widened, its name cut short.
fit :: F.Brain -> F.Brain
fit b = b { name = take brainNameMax b.name, net = Net.widen nFeatures b.net }

-- | The built-in brain.
builtin :: Maybe F.Brain
builtin = map (\b -> (fit b) { name = T.builtinWeights, games = Preset.games }) (head (F.parseBase64 Preset.weights))

-- | The most numbers that all the brains loaded together may hold once widened (`fitAll`). It
-- | bounds the memory that a file or the stored brains can take up, whatever their headers say.
widenBudget :: Number
widenBudget = 4194304.0

-- | How many numbers a brain holds once widened for this game: its first layer (`nFeatures`
-- | weights per hidden unit), its hidden offsets, its output weights and its output offset. A
-- | Number, so that a very large brain cannot wrap around.
widenedSize :: F.Brain -> Number
widenedSize b = toNumber b.net.hid * (toNumber (max b.net.inp nFeatures) + 2.0) + 1.0

-- | The leading brains whose widened numbers, all together, fit `widenBudget`: the first one that
-- | would not fit, and those after it, are left out. Nothing is widened to decide this.
withinBudget :: forall a. (a -> Number) -> Array a -> Array a
withinBudget size = reverse <<< go 0.0 []
  where
  -- the kept ones are collected backwards, so that this is a loop
  go used kept xs = case uncons xs of
    Nothing -> kept
    Just r ->
      let
        total = used + size r.head
      in
        if total <= widenBudget then go total (cons r.head kept) r.tail else kept

-- | Brains read from a file or from storage, made fit for this game, in order, while the widened
-- | numbers last (`withinBudget`).
fitAll :: Array F.Brain -> Array F.Brain
fitAll = map fit <<< withinBudget widenedSize

-- | A brain that has learned nothing yet.
newBrain :: Int -> String -> Memory
newBrain id name = { id, name, net: newNet (netSeed + id), games: 0, learn: false }

-- | The saved brain numbers, in order and without repeats.
ids :: Effect (Array Int)
ids = (sort <<< nub <<< mapMaybe fromString <<< split (Pattern ",")) <$> storeGet idsKey ""

-- | Store the list of brain numbers.
writeIds :: Array Int -> Effect Unit
writeIds = storeSet idsKey <<< joinWith "," <<< map show

-- | A number no brain has yet.
nextId :: Effect Int
nextId = maybe firstId (_ + 1) <<< maximum <$> ids

-- | A brain by its number: the built-in one, or one kept in storage.
loadSlot :: Int -> Effect (Maybe F.Brain)
loadSlot id = if id == builtinId then pure builtin else loadStored id

-- | What a stored text holds, read the three ways in which versions of the game kept them: the
-- | brain, and whether its count matches its sizes as numbers (`exact`, see `Net.fromText`).
readStored :: String -> String -> Maybe { brain :: F.Brain, exact :: Boolean }
readStored name raw
  | take 1 raw == "{" = map (\brain -> { brain, exact: true }) (head (F.parseBrains raw))
  | otherwise = case split (Pattern ";") raw of
      [ _ ] -> map (\brain -> { brain, exact: true }) (head (F.parseBase64 raw))
      [ games, text ] -> do
        r <- Net.fromText text
        pure { brain: { name, games: fromMaybe 0 (fromString games), net: r.net }, exact: r.exact }
      _ -> Nothing

-- | A brain kept in storage. Its text is base64 of a safetensors file; earlier versions kept
-- | JSON, and before that "games;numbers". It is not widened here: `fitAll` does that, within
-- | the budget.
loadStored :: Int -> Effect (Maybe F.Brain)
loadStored id = do
  name <- storeGet (nameKey id) ""
  raw <- storeGet (slotKey id) ""
  let
    -- a count that matches its sizes only by wrapping is left out, and so is a network with more
    -- inputs than this game uses: it would be read past its weights
    found = do
      r <- readStored name raw
      if r.exact then Just r.brain else Nothing
    named b = if b.name == "" then b { name = defaultName id } else b { name = take brainNameMax b.name }
    fitting b = if b.net.inp <= nFeatures then Just b else Nothing
  pure (map named (found >>= fitting))

-- | All brains, the built-in one first, then the stored ones by number. The page looks at them
-- | every frame, and each has a whole network to read, so the list is remembered until a brain
-- | is stored or deleted (`listed`). A stored brain that cannot be read, or that lies beyond the
-- | widened budget, is listed as refused (`Slot`).
slots :: Effect (Array Slot)
slots = Ref.read listed >>= case _ of
  Just list -> pure list
  Nothing -> do
    is <- ids
    -- only the names, games and widened sizes are kept, so each network can be let go at once
    found <- for (cons builtinId is) \id -> loadSlot id >>= case _ of
      Just s -> pure { id, name: s.name, games: s.games, size: Just (widenedSize s) }
      Nothing -> do
        name <- storeGet (nameKey id) ""
        pure { id, name: if name == "" then defaultName id else take brainNameMax name, games: 0, size: Nothing }
    let
      -- the brains that fit the budget, in order; the others, and those that could not be read, are refused
      kept = map _.id (withinBudget (fromMaybe 0.0 <<< _.size) (filter (isJust <<< _.size) found))
      list = map (\f -> { id: f.id, name: f.name, games: f.games, refused: f.id /= builtinId && not (elem f.id kept) }) found
    Ref.write (Just list) listed
    pure list

-- | That list, while it holds.
listed :: Ref (Maybe (Array Slot))
listed = unsafePerformEffect (Ref.new Nothing)

-- | What is stored has changed, here or in another tab: read it again when next asked.
rereadSlots :: Effect Unit
rereadSlots = Ref.write Nothing listed

-- | Keep a brain, adding it to the list if it is new. The built-in brain is not stored. Gives
-- | whether it is kept: its text is written and, read back, is the same, and its number is in the
-- | list of numbers.
saveSlot :: Memory -> Effect Boolean
saveSlot m
  | m.id == builtinId = pure false
  | otherwise = do
      let text = F.brainBase64 m
      -- what was stored under this number before, and whether it was listed, to put back on refusal
      prev <- storeGet (slotKey m.id) ""
      wasListed <- elem m.id <$> ids
      storeSet (slotKey m.id) text
      is <- ids
      unless (elem m.id is) (writeIds (is <> [ m.id ]))
      back <- storeGet (slotKey m.id) ""
      listed' <- ids
      rereadSlots
      if back /= text || not (elem m.id listed') then restore prev wasListed *> pure false
      else do
        -- kept only if it can be opened, as the list decides: one over the widened budget is refused
        usable <- isJust <$> openBrain m.id
        unless usable (restore prev wasListed)
        pure usable
  where
  -- the previous text comes back (the key goes if there was none), and the number is listed only if it was
  restore prev wasListed = do
    if prev == "" then storeRemove (slotKey m.id) else storeSet (slotKey m.id) prev
    cur <- ids
    unless (wasListed == elem m.id cur) (writeIds (if wasListed then cur <> [ m.id ] else filter (_ /= m.id) cur))
    rereadSlots

-- | Forget a stored brain (its number leaves the list and the network is emptied). The best-chain
-- | pointers kept under its number go too, and so does every best-slot pointer that names its
-- | number (a later brain may be given that number, and would take over the best network);
-- | the other pointers stay.
deleteSlot :: Int -> Effect Unit
deleteSlot id = when (id /= builtinId) do
  is <- ids
  writeIds (filter (_ /= id) is)
  storeSet (slotKey id) ""
  storeRemove (bestSlotKey id)
  storeRemove (bestChainKey id)
  keys <- storeKeys
  for_ (filter (\k -> isJust (stripPrefix (Pattern "bestslot-") k)) keys) \k -> do
    v <- storeGet k ""
    when (v == show id) (storeRemove k)
  rereadSlots

-- | Where the longest chain found while practising the brain `id`, and the slot holding
-- | the network that made it, are stored.
bestChainKey :: Int -> String
bestChainKey id = "bestchain-" <> show id

-- | Where the number of the brain that keeps a brain's best network is stored.
bestSlotKey :: Int -> String
bestSlotKey id = "bestslot-" <> show id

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

-- | A brain as it is put to use. It is widened here, and left out if it alone is over the budget,
-- | or if the list refuses it (`slots`).
openBrain :: Int -> Effect (Maybe Memory)
openBrain id = do
  learn <- learnSetting
  listedAll <- slots
  found <- if any (\s -> s.id == id && s.refused) listedAll then pure Nothing else loadSlot id
  pure (map (\s -> { id, name: s.name, net: s.net, games: s.games, learn: learn && id /= builtinId }) (head (fitAll (maybe [] pure found))))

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

-- | The brain in use. If it is not usable (its text is unreadable, refused by the checks of this
-- | game, or over the widened budget), the built-in brain is used instead: never a fresh brain
-- | under a number that may hold stored text, since saving would write over it.
loadBrain :: Effect Memory
loadBrain = do
  migrate
  cur <- fromMaybe builtinId <<< fromString <$> storeGet currentKey (show builtinId)
  is <- ids
  -- text kept under the number in use, listed or not
  stored <- storeGet (slotKey cur) ""
  let pick = if cur == builtinId || elem cur is || stored /= "" then cur else fromMaybe builtinId (maximum is)
  loaded <- openBrain pick
  shown <- if isNothing loaded then openBrain builtinId else pure loaded
  pure (fromMaybe (newBrain builtinId T.builtinWeights) shown)

-- | Every saved brain that can be used, for a file (in number order). Refused ones are left out.
brainsList :: Effect (Array F.Brain)
brainsList = do
  listedAll <- slots
  let usable = map _.id (filter (\s -> not s.refused && s.id /= builtinId) listedAll)
  map fit <<< catMaybes <$> for usable loadSlot

-- | The brains read from a file, ready to be saved under new numbers. Ones whose network has
-- | more inputs than this game uses are left out, and so are those after the widened numbers run
-- | out (`fitAll`).
fromFile :: Array F.Brain -> Array F.Brain
fromFile = fitAll <<< filter (\b -> b.net.inp <= nFeatures)
