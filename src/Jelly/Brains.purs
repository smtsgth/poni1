-- | Storage layout, all in the browser's local storage:
-- |   jelly-nn-ids          the brain numbers, comma-separated
-- |   jelly-nn-<id>         the network, as base64 text of a safetensors file
-- |   jelly-nn-name-<id>    its name
-- |   jelly-nn-cur          the number of the brain in use
-- |   jelly-nnlearn         "1" if play teaches the brain
-- | Older versions stored the network as JSON or as one line of numbers; `loadSlot` still
-- | reads those. Networks read from a file with fewer inputs are widened (`Net.widen`).
-- |
-- | Neural CPU weights kept in the browser: any number of saved brains, one of
-- | them in use. Each brain has a number, a name, its games and its network.
module Jelly.Brains
  ( Slot
  , slots
  , loadBrain
  , loadSlot
  , saveSlot
  , deleteSlot
  , setCurrent
  , newBrain
  , brainsList
  , fromFile
  ) where

import Prelude

import Data.Array (filter, find, head, mapMaybe, sort)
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
import Jelly.Dom (storeGet, storeSet)
import Jelly.Net as Net

-- | What the list of saved brains shows.
type Slot = { id :: Int, name :: String, games :: Int }

-- | Where the list of brain numbers is stored.
idsKey :: String
idsKey = "jelly-nn-ids"

slotKey :: Int -> String
slotKey id = "jelly-nn-" <> show id

nameKey :: Int -> String
nameKey id = "jelly-nn-name-" <> show id

-- | A brain that has learned nothing yet.
newBrain :: Int -> String -> Memory
newBrain id name = { id, name, net: newNet (2024 + id), games: 0, learn: true }

-- | The saved brain numbers, in order.
ids :: Effect (Array Int)
ids = (sort <<< mapMaybe fromString <<< split (Pattern ",")) <$> storeGet idsKey ""

-- | Store the list of brain numbers.
writeIds :: Array Int -> Effect Unit
writeIds = storeSet idsKey <<< joinWith "," <<< map show

-- | Games and network of a saved brain.
loadSlot :: Int -> Effect (Maybe { name :: String, games :: Int, net :: Net.Net })
loadSlot id = do
  name <- storeGet (nameKey id) ""
  raw <- storeGet (slotKey id) ""
  let
    called n = if n == "" then "ニューラル" <> show id else n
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

-- | All saved brains, by number.
slots :: Effect (Array Slot)
slots = do
  is <- ids
  found <- for is \id -> map (\s -> { id, name: s.name, games: s.games }) <$> loadSlot id
  pure (mapMaybe identity found)

-- | Keep a brain, adding it to the list if it is new.
saveSlot :: Memory -> Effect Unit
saveSlot m = do
  storeSet (slotKey m.id) (F.brainBase64 m)
  storeSet "jelly-nnlearn" (if m.learn then "1" else "0")
  is <- ids
  when (find (_ == m.id) is == Nothing) (writeIds (is <> [ m.id ]))

-- | Forget a brain (its number leaves the list and the network is emptied).
deleteSlot :: Int -> Effect Unit
deleteSlot id = do
  is <- ids
  writeIds (filter (_ /= id) is)
  storeSet (slotKey id) ""

-- | Which brain is in use.
setCurrent :: Int -> Effect Unit
setCurrent = storeSet "jelly-nn-cur" <<< show

-- | The brain in use. The single brain of earlier versions becomes brain 1.
loadBrain :: Effect Memory
loadBrain = do
  learn <- storeGet "jelly-nnlearn" "1"
  old <- storeGet "jelly-nn" ""
  is <- ids
  when (is == [] && old /= "") do
    storeSet (slotKey 1) old
    storeSet (nameKey 1) "ニューラル1"
    writeIds [ 1 ]
  cur <- fromMaybe 1 <<< fromString <$> storeGet "jelly-nn-cur" "1"
  all' <- ids
  let pick = if find (_ == cur) all' /= Nothing then cur else fromMaybe 1 (maximum all')
  loaded <- loadSlot pick
  pure case loaded of
    Just s -> { id: pick, name: s.name, net: s.net, games: s.games, learn: learn == "1" }
    Nothing -> (newBrain 1 "ニューラル1") { learn = learn == "1" }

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
