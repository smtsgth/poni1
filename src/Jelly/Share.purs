-- | Sharing between devices, through a secret gist (`FFI.Gist`). Weights and records are
-- | merged: of weights with one name the copy with more games wins, records are put together.
-- | Settings cannot be merged, so they are sent or received as a whole.
module Jelly.Share (wireShare) where

import Prelude

import Data.Array (find, length)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int (fromString)
import Data.Map as M
import Data.Maybe (fromMaybe, maybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_, message)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import FFI.Browser (reload)
import FFI.Files as F
import FFI.Gist as Gist
import Jelly.App (App)
import Jelly.Brains (brainsList, builtinId, fromFile, nextId, saveSlot, slots)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Practice (keep, useBrain)
import Jelly.Records as Records
import Jelly.Settings as S
import Jelly.Text as T
import Jelly.Widgets (choose)
import Promise.Aff (toAffE)

-- | The token, typed once on each device and kept in its browser, and the three buttons.
wireShare :: App -> Effect Unit
wireShare app = do
  D.byId Id.shareToken >>= \el -> do
    D.storeGet tokenKey "" >>= D.setValue el
    D.onChange el (D.storeSet tokenKey)
  button Id.shareSync (syncAll app)
  button Id.shareSend sendSettings
  button Id.shareReceive receiveSettings
  where
  tokenKey = "gist-token"

-- | A button that does something with the gist: it needs a token, cannot be pressed again
-- | meanwhile, and says how it went (`act` gives the words).
button :: String -> (String -> Aff String) -> Effect Unit
button id act = D.byId id >>= \el -> D.onClick el do
  token <- D.byId Id.shareToken >>= D.getValue
  if token == "" then say T.syncNoToken
  else do
    D.setDisabled el true
    say T.syncing
    launchAff_ do
      done <- attempt (act token)
      liftEffect do
        D.setDisabled el false
        say case done of
          Right text -> text
          Left e -> case message e of
            "0" -> T.syncOffline
            "401" -> T.syncBadToken
            "403" -> T.syncBadToken
            "404" -> T.syncBadToken
            _ -> T.syncFailed
  where
  say = D.setTextId Id.shareMessage

-- | All the files the game keeps in its gist.
files :: Array String
files = [ T.gistFile, T.gistRecords, T.gistSettings ]

-- | The text of one of them, and writing it.
get :: String -> String -> Aff String
get token name = toAffE (Gist.getFile token files name)

put :: String -> String -> String -> Aff Unit
put token name text = toAffE (Gist.putFile token files name text)

-- | Named texts as a map, and back.
unpack :: String -> M.Map String String
unpack = M.fromFoldable <<< map (\x -> Tuple x.name x.text) <<< Gist.readTexts

pack :: M.Map String String -> String
pack m = Gist.writeTexts (map (\(Tuple name text) -> { name, text }) (M.toUnfoldable m))

-- | Merge the weights, then the records.
syncAll :: App -> String -> Aff String
syncAll app token = do
  weights <- syncWeights app token
  games <- syncRecords app token
  pure (T.synced { got: weights.got, sent: weights.sent, games })

-- | By name, the copy of some weights with more games wins, here and in the gist.
syncWeights :: App -> String -> Aff { got :: Int, sent :: Int }
syncWeights app token = do
  text <- get token T.gistFile
  here <- liftEffect do
    -- what the brain on the card has learned since it was last stored goes too
    keep app identity
    brainsList
  let merged = F.mergeBrains (F.parseBrains text) here
  liftEffect (receive app (fromFile merged.incoming))
  when (merged.sent > 0) $ put token T.gistFile (F.brainsJson merged.all)
  pure { got: length merged.incoming, sent: merged.sent }

-- | Store weights that came from another device: over the stored ones of the same name, or under
-- | a new number. The one in use stays in use.
receive :: App -> Array F.Brain -> Effect Unit
receive app brains = for_ brains \b -> do
  stored <- slots
  id <- maybe nextId (pure <<< _.id) (find (\s -> s.id /= builtinId && s.name == b.name) stored)
  saveSlot { id, name: b.name, net: b.net, games: b.games, learn: false }
  m <- Ref.read app.brain
  when (m.id == id) (useBrain app id)

-- | Put the records together, and the high score with them; gives how many games were new here.
syncRecords :: App -> String -> Aff Int
syncRecords app token = do
  there <- unpack <$> get token T.gistRecords
  out <- liftEffect do
    device <- deviceName
    added <- Records.merge there
    Records.saveOthers device there
    g <- Ref.read app.g
    let hi = max g.hi (fromMaybe 0 (M.lookup "hi" there >>= fromString))
    choose @"hi" app S.hiChoice hi
    mine <- Records.export device there
    pure { added, texts: M.insert "hi" (show hi) mine }
  when (pack out.texts /= pack there) $ put token T.gistRecords (pack out.texts)
  pure out.added

-- | A name for this device, made up the first time.
deviceName :: Effect String
deviceName = D.storeGet key "" >>= case _ of
  "" -> do
    name <- show <$> randomInt 1 2000000000
    D.storeSet key name
    pure name
  name -> pure name
  where
  key = "device-id"

-- | Put this device's settings in the gist, in place of what was there.
sendSettings :: String -> Aff String
sendSettings token = do
  texts <- liftEffect $ M.fromFoldable <$> traverse (\k -> Tuple k <$> D.storeGet k "") S.sharedKeys
  put token T.gistSettings (pack (M.filter (_ /= "") texts))
  pure T.settingsSent

-- | Take the settings from the gist and start the page afresh with them.
receiveSettings :: String -> Aff String
receiveSettings token = do
  there <- unpack <$> get token T.gistSettings
  if M.isEmpty there then pure T.noSharedSettings
  else liftEffect do
    for_ S.sharedKeys \k -> maybe (D.storeRemove k) (D.storeSet k) (M.lookup k there)
    reload
    pure T.syncing
