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
  ) where

import Prelude

import Data.Array (filter, find, mapMaybe, sort)
import Data.Foldable (maximum)
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, split)
import Data.Traversable (for)
import Effect (Effect)
import Jelly.AI.Neural (Memory, newNet)
import Jelly.Dom (storeGet, storeSet)
import Jelly.Net as Net

-- | What the list of saved brains shows.
type Slot = { id :: Int, name :: String, games :: Int }

idsKey :: String
idsKey = "jelly-nn-ids"

slotKey :: Int -> String
slotKey id = "jelly-nn-" <> show id

nameKey :: Int -> String
nameKey id = "jelly-nn-name-" <> show id

-- | A brain that has learned nothing yet.
newBrain :: Int -> String -> Memory
newBrain id name = { id, name, net: newNet (2024 + id), games: 0, learn: true }

ids :: Effect (Array Int)
ids = (sort <<< mapMaybe fromString <<< split (Pattern ",")) <$> storeGet idsKey ""

writeIds :: Array Int -> Effect Unit
writeIds = storeSet idsKey <<< joinWith "," <<< map show

-- | Games and network of a saved brain.
loadSlot :: Int -> Effect (Maybe { name :: String, games :: Int, net :: Net.Net })
loadSlot id = do
  name <- storeGet (nameKey id) ""
  raw <- storeGet (slotKey id) ""
  pure case split (Pattern ";") raw of
    [ games, text ] | Just net <- Net.fromText text -> Just { name: if name == "" then "ニューラル" <> show id else name, games: fromMaybe 0 (fromString games), net }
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
  storeSet (slotKey m.id) (show m.games <> ";" <> Net.toText m.net)
  storeSet (nameKey m.id) m.name
  storeSet "jelly-nnlearn" (if m.learn then "1" else "0")
  is <- ids
  when (find (_ == m.id) is == Nothing) (writeIds (is <> [ m.id ]))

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
