-- | Sharing between devices, through a secret gist (`FFI.Gist`). Once a token is typed in,
-- | records and settings are shared by themselves: records are merged, and of the settings those
-- | changed later win. Both can be sent and received by hand too; weights only so, as chosen.
-- | Also here: saving everything to a file and restoring it.
module Jelly.Share (wireShare) where

import Prelude

import Data.Array (any, delete, elem, filter, find, length, nubByEq, null, snoc)
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Int (fromString)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number as Number
import Data.String (Pattern(..), stripPrefix, trim)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, Error, attempt, launchAff_, message)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import FFI.Browser (reload)
import FFI.Files as F
import FFI.Gist as Gist
import Jelly.App (App, follow)
import Jelly.Brains (brainsList, builtinId, fromFile, nextId, saveSlot, slots)
import Jelly.Config (syncEveryMs, syncRetryMs)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Practice (keep, useBrain)
import Jelly.Records as Records
import Jelly.Settings as S
import Jelly.Text as T
import Jelly.View (neuralTab, openTab, settingsTab, showTab)
import Jelly.Widgets (choose)
import Promise.Aff (toAffE)

-- ---- what is stored under which name ----

-- | The token.
tokenKey :: String
tokenKey = "gist-token"

-- | The settings as last looked at, when they last became so, and that time as last shared
-- | (see `observeSettings`). `atKey` is the time's name in the gist too.
seenKey :: String
seenKey = "settings-seen"

atKey :: String
atKey = "settings-at"

-- | The time the gist carried for the settings when this device last took them or put its own, as
-- | the gist had it (not clamped to now). While the gist still carries it, a difference is a change
-- | made here.
heldKey :: String
heldKey = "settings-held-at"

pushedKey :: String
pushedKey = "settings-pushed"

-- | A name for this device, under which its totals are shared.
deviceKey :: String
deviceKey = "device-id"

-- | Which tab to come back to over a fresh start of the page, and whether it follows a restore.
reopenKey :: String
reopenKey = "share-reopen"

restoredKey :: String
restoredKey = "restored"

-- | The name in a backup that says it is one.
backupMark :: String
backupMark = "backup"

-- ---- the bar at the foot of the setup screen ----

-- | The token, typed once on each device and kept in its browser; the buttons for the weights,
-- | and for settings and records; and the sharing of records and settings by themselves: at once,
-- | and then whenever a look (every `syncEveryMs`) finds that something has changed here.
wireShare :: App -> Effect Unit -> Effect Unit
wireShare app redrawRecords = do
  auto <- newAuto
  D.byId Id.shareToken >>= \el -> do
    D.storeGet tokenKey "" >>= D.setValue el
    D.onChange el \token -> do
      let trimmed = trim token
      D.setValue el trimmed
      D.storeSet tokenKey trimmed
      -- (a device that has just been given its token takes what is shared)
      share app redrawRecords auto true
  D.byId Id.shareSend >>= \el -> D.onClick el (offerWeights app Send)
  D.byId Id.shareReceive >>= \el -> D.onClick el (offerWeights app Receive)
  D.onClickId Id.shareDelete (offerWeights app Delete)
  D.byId Id.syncSend >>= \el -> D.onClick el (run el (sendAll app))
  D.byId Id.syncReceive >>= \el -> D.onClick el (run el (receiveAll app redrawRecords))
  wireBackup
  follow app openTab \tab -> do
    let weights = tab == neuralTab || tab == settingsTab
    D.setHiddenId Id.syncRow (tab /= settingsTab)
    D.setHiddenId Id.backupRow (tab /= settingsTab)
    D.setTextId Id.shareWhat (if weights then T.weightsBar else "")
    for_ [ Id.shareSend, Id.shareReceive, Id.shareDelete ] \id -> D.setHiddenId id (not weights)
    D.setHiddenId Id.sharePick true
    D.setTextId Id.shareMessage ""
  -- after shared settings have started the page afresh: back to the tab that was open
  D.storeGet reopenKey "" >>= \s -> for_ (fromString s) \tab -> do
    D.storeRemove reopenKey
    showTab tab
    -- (after the bar has been drawn for that tab, which empties the message)
    restored <- D.storeGet restoredKey ""
    D.storeRemove restoredKey
    D.after 100 (say (if restored == "" then T.settingsReceived else T.restored))
  share app redrawRecords auto true
  D.every syncEveryMs (share app redrawRecords auto false)

-- | What the sharing by itself remembers: whether it is at work, when it last failed, and the
-- | records as they were when last shared.
type Auto = { busy :: Ref Boolean, failedAt :: Ref Number, records :: Ref String }

-- | As at the start: idle, never failed, nothing shared.
newAuto :: Effect Auto
newAuto = { busy: _, failedAt: _, records: _ } <$> Ref.new false <*> Ref.new 0.0 <*> Ref.new ""

-- | Share what needs it. `whole` is for the start (and a new token): the gist is read even if
-- | nothing has changed here, and settings changed later elsewhere are taken over.
share :: App -> Effect Unit -> Auto -> Boolean -> Effect Unit
share app redrawRecords auto whole = do
  token <- D.byId Id.shareToken >>= D.getValue
  seen <- observeSettings
  stamp <- Records.stamp
  shared <- Ref.read auto.records
  pushed <- D.storeGet pushedKey ""
  busy <- Ref.read auto.busy
  failedAt <- Ref.read auto.failedAt
  now <- D.nowMs
  let
    records = whole || stamp /= shared
    settings = whole || show seen.at /= pushed
    -- after a failure, not at every look
    waiting = not whole && now - failedAt < syncRetryMs
  when (token /= "" && not busy && not waiting && (records || settings)) do
    Ref.write true auto.busy
    launchAff_ do
      done <- attempt do
        when records do
          void $ syncRecords app token
          liftEffect do
            Records.stamp >>= (_ `Ref.write` auto.records)
            redrawRecords
        when settings $ syncSettings app token whole
      liftEffect do
        Ref.write false auto.busy
        case done of
          Left e -> do
            Ref.write now auto.failedAt
            say (failed e)
          Right _ -> pure unit

-- | By hand: this device's settings replace those in the gist, and the records are merged.
sendAll :: App -> String -> Aff String
sendAll app token = do
  _ <- syncRecords app token
  here <- liftEffect do
    _ <- observeSettings
    now <- D.nowMs
    D.storeSet atKey (show now)
    observeSettings
  putSettings token here
  pure T.sentAll

-- | By hand: the settings in the gist replace those here, whichever were changed later, and the
-- | records are merged.
receiveAll :: App -> Effect Unit -> String -> Aff String
receiveAll app redrawRecords token = do
  _ <- syncRecords app token
  there <- unpack <$> get token T.gistSettings
  liftEffect do
    redrawRecords
    { running, training } <- Ref.read app.g
    watching <- Ref.read app.watching
    case M.lookup atKey there >>= Number.fromString of
      Nothing -> pure T.noSharedSettings
      Just at
        | running || training || isJust watching -> pure T.notNow
        | otherwise -> do
            takeSettings (M.delete atKey there) at
            pure T.syncing

-- | Put settings from the gist in place of those here, and start the page afresh with them. A time
-- | later than now is taken as now; `heldKey` keeps the time as the gist has it.
takeSettings :: M.Map String String -> Number -> Effect Unit
takeSettings theirs at = do
  took <- min at <$> D.nowMs
  for_ S.sharedKeys \k -> maybe (D.storeRemove k) (D.storeSet k) (M.lookup k theirs)
  D.storeSet seenKey (pack (comparable theirs))
  D.storeSet atKey (show took)
  D.storeSet pushedKey (show took)
  D.storeSet heldKey (show at)
  openTab >>= (D.storeSet reopenKey <<< show)
  reload

-- ---- everything in a file ----

-- | The buttons that save everything kept here to a file, and put it back from one. Restoring
-- | replaces what is here, so it takes a second press, and starts the page afresh.
wireBackup :: Effect Unit
wireBackup = do
  D.onClickId Id.backupSave do
    keys <- D.storeKeys
    texts <- traverse (\k -> Tuple k <$> D.storeGet k "") (filter backedUp keys)
    F.download T.backupAll (pack (M.insert backupMark "1" (M.fromFoldable texts)))
    say T.backupSaved
  armed <- Ref.new false
  let
    arm on = do
      Ref.write on armed
      D.setTextId Id.backupLoad (if on then T.restoreSure else T.restore)
  arm false
  D.onClickId (Id.tabButton settingsTab) (arm false)
  D.onClickId Id.backupLoad do
    sure <- Ref.read armed
    if not sure then arm true
    else do
      arm false
      F.pickText \text -> do
        let there = unpack text
        if not (M.member backupMark there) then say T.notBackup
        else do
          keys <- D.storeKeys
          for_ (filter backedUp keys) D.storeRemove
          forWithIndex_ there \k v -> when (backedUp k) (D.storeSet k v)
          D.storeSet reopenKey (show settingsTab)
          D.storeSet restoredKey "1"
          reload

-- | What goes into a backup: all but the token, which is a secret, what sharing notes about
-- | itself, and the time of the last clearing, which must not go back.
backedUp :: String -> Boolean
backedUp k = k /= backupMark && not (elem k [ tokenKey, deviceKey, seenKey, atKey, heldKey, pushedKey, Records.clearedKey, reopenKey, restoredKey ])
  && not (isJust (stripPrefix (Pattern "others-") k))

-- | Do something with the gist for a press of `el`: it needs a token, `el` cannot be pressed
-- | again meanwhile, and the message says how it went (`act` gives the words).
run :: D.Element -> (String -> Aff String) -> Effect Unit
run el act = withToken \token -> do
  D.setDisabled el true
  say T.syncing
  launchAff_ do
    done <- attempt (act token)
    liftEffect do
      D.setDisabled el false
      say (either failed identity done)

-- | Go on with the token, or say that one is needed.
withToken :: (String -> Effect Unit) -> Effect Unit
withToken go = D.byId Id.shareToken >>= D.getValue >>= \token ->
  if token == "" then say T.syncNoToken else go token

-- | Put words in the bar.
say :: String -> Effect Unit
say = D.setTextId Id.shareMessage

-- | What to say when GitHub did not do as asked.
failed :: Error -> String
failed e = case message e of
  "0" -> T.syncOffline
  "401" -> T.syncBadToken
  "403" -> T.syncBadToken
  "404" -> T.syncBadToken
  _ -> T.syncFailed

-- | The weights in the gist.
sharedWeights :: String -> Aff (Array F.Brain)
sharedWeights token = F.parseBrains <$> get token T.gistFile

-- | Weights as the list to choose from shows them.
type Choosable = { name :: String, games :: Int }

choosable :: F.Brain -> Choosable
choosable b = { name: b.name, games: b.games }

-- | What can be done with chosen weights.
data Offer = Send | Receive | Delete

derive instance Eq Offer

-- | Open the list of the weights that can be sent from here, or received from the gist or
-- | deleted there, with a button that does so with those that are pressed.
offerWeights :: App -> Offer -> Effect Unit
offerWeights app offer = withToken \token -> do
  say ""
  case offer of
    Send -> do
      keep app identity
      m <- Ref.read app.brain
      own <- ownWeights
      list (map choosable own) [ m.name ] T.weightsSend sendWeights
    Receive -> fromGist token T.weightsReceive (receiveWeights app)
    Delete -> fromGist token T.weightsDelete deleteWeights
  where
  fromGist token word act = do
    say T.syncing
    launchAff_ do
      done <- attempt (sharedWeights token)
      liftEffect case done of
        Left e -> say (failed e)
        Right there -> do
          say ""
          list (map choosable there) [] word act
  list :: Array Choosable -> Array String -> String -> (Array String -> String -> Aff String) -> Effect Unit
  list weights first word act = do
    host <- D.byId Id.sharePick
    D.clear host
    D.setHidden host (null weights)
    if null weights then say (if offer == Send then T.noOwnWeights else T.noSharedWeights)
    else do
      chosen <- Ref.new (filter (\n -> any (\w -> w.name == n) weights) first)
      for_ weights \w -> do
        chip <- D.addNew host "button" [ Tuple "type" "button" ] (T.slotChoice w.name w.games)
        D.setPressed chip (elem w.name first)
        D.onClick chip do
          names <- Ref.modify (\ns -> if elem w.name ns then delete w.name ns else snoc ns w.name) chosen
          D.setPressed chip (elem w.name names)
      go <- D.addNew host "button" [ Tuple "type" "button", Tuple "class" "go" ] word
      -- deleting cannot be undone, so it takes a second press
      armed <- Ref.new false
      D.onClick go do
        names <- Ref.read chosen
        sure <- Ref.read armed
        if null names then say T.pickWeights
        else if offer == Delete && not sure then do
          Ref.write true armed
          say T.deleteSure
        else run go \token -> do
          words <- act names token
          liftEffect (D.setHidden host true)
          pure words

-- | The stored weights that can be sent, one for each name. (The built-in ones are everywhere
-- | already.)
ownWeights :: Effect (Array F.Brain)
ownWeights = do
  all' <- brainsList
  pure (nubByEq (\a b -> a.name == b.name) (filter (\b -> b.name /= T.builtinWeights) all'))

-- | Put the weights of these names in the gist, over those of the same names there, however
-- | many games either has played.
sendWeights :: Array String -> String -> Aff String
sendWeights names token = do
  mine <- liftEffect (filter (\b -> elem b.name names) <$> ownWeights)
  there <- sharedWeights token
  put token T.gistFile (F.brainsJson (filter (\b -> not (elem b.name names)) there <> mine))
  pure (T.weightsSent (length mine))

-- | Take the weights of these names out of the gist; those stored on devices stay.
deleteWeights :: Array String -> String -> Aff String
deleteWeights names token = do
  there <- sharedWeights token
  let rest = filter (\b -> not (elem b.name names)) there
  put token T.gistFile (F.brainsJson rest)
  pure (T.weightsDeleted (length there - length rest))

-- | Take the weights of these names from the gist, over those of the same names here.
receiveWeights :: App -> Array String -> String -> Aff String
receiveWeights app names token = do
  there <- sharedWeights token
  let got = fromFile (filter (\b -> elem b.name names) there)
  liftEffect (receive app got)
  pure (T.weightsReceived (length got))

-- | All the files the game keeps in its gist.
files :: Array String
files = [ T.gistFile, T.gistRecords, T.gistSettings ]

-- | The text of one of them, and writing it.
get :: String -> String -> Aff String
get token name = toAffE (Gist.getFile token files name)

-- | Write one of the files.
put :: String -> String -> String -> Aff Unit
put token name text = toAffE (Gist.putFile token files name text)

-- | Named texts as a map, and back.
unpack :: String -> M.Map String String
unpack = M.fromFoldable <<< map (\x -> Tuple x.name x.text) <<< Gist.readTexts

-- | The map as the text of a file.
pack :: M.Map String String -> String
pack m = Gist.writeTexts (map (\(Tuple name text) -> { name, text }) (M.toUnfoldable m))

-- | Of named texts, only those of the shared settings: anything else in the gist is not taken.
sharedOnly :: M.Map String String -> M.Map String String
sharedOnly = M.filterWithKey \k _ -> elem k S.sharedKeys

-- | The shared settings as they are compared: a setting whose text is empty counts as absent, as
-- | it does here (`observeSettings`), so that an empty one in the gist does not cause a write again
-- | and again.
comparable :: M.Map String String -> M.Map String String
comparable = M.filter (_ /= "") <<< sharedOnly

-- | Store weights that came from another device: over the stored ones of the same name, or under
-- | a new number. The one in use stays in use.
receive :: App -> Array F.Brain -> Effect Unit
receive app brains = for_ brains \b -> do
  stored <- slots
  id <- maybe nextId (pure <<< _.id) (find (\s -> s.id /= builtinId && not s.refused && s.name == b.name) stored)
  void $ saveSlot { id, name: b.name, net: b.net, games: b.games, learn: false }
  m <- Ref.read app.brain
  when (m.id == id) (useBrain app id)

-- | Put the records together, and the high score with them; gives how many games were new here.
syncRecords :: App -> String -> Aff Int
syncRecords app token = do
  there <- unpack <$> get token T.gistRecords
  out <- liftEffect do
    device <- deviceName
    -- whichever side cleared its records later clears the other
    here <- Records.clearedAt
    let cleared = fromMaybe 0.0 (M.lookup "cleared" there >>= Number.fromString)
    when (cleared > here) do
      Records.clear cleared
      choose @"hi" app S.hiChoice 0
    let seen = if here > cleared then M.empty else there
    added <- Records.merge seen
    Records.saveOthers device seen
    g <- Ref.read app.g
    let hi = max g.hi (fromMaybe 0 (M.lookup "hi" seen >>= fromString))
    choose @"hi" app S.hiChoice hi
    mine <- Records.export device seen
    pure { added, texts: M.insert "cleared" (show (max here cleared)) (M.insert "hi" (show hi) mine) }
  when (pack out.texts /= pack there) $ put token T.gistRecords (pack out.texts)
  pure out.added

-- | A name for this device, made up the first time.
deviceName :: Effect String
deviceName = D.storeGet deviceKey "" >>= case _ of
  "" -> do
    name <- show <$> randomInt 1 2000000000
    D.storeSet deviceKey name
    pure name
  name -> pure name

-- ---- the settings ----
-- What is stored about them here: the settings as last looked at, when they last became so
-- (ms since 1970; 0: as they were before sharing), and that time as last shared. In the gist
-- they stand under their own keys, with the time under `atKey`.

-- | The settings here as they are now, and since when. A change since the last look is noted.
observeSettings :: Effect { texts :: String, at :: Number }
observeSettings = do
  pairs <- traverse (\k -> Tuple k <$> D.storeGet k "") S.sharedKeys
  let texts = pack (M.filter (_ /= "") (M.fromFoldable pairs))
  seen <- D.storeGet seenKey ""
  at <- fromMaybe 0.0 <<< Number.fromString <$> D.storeGet atKey ""
  if seen == texts then pure { texts, at }
  else do
    D.storeSet seenKey texts
    -- (the first look is no change)
    now <- if seen == "" then pure at else D.nowMs
    D.storeSet atKey (show now)
    pure { texts, at: now }

-- | Put the settings here in the gist, with when they became so.
putSettings :: String -> { texts :: String, at :: Number } -> Aff Unit
putSettings token here = do
  put token T.gistSettings (pack (M.insert atKey (show here.at) (unpack here.texts)))
  liftEffect do
    D.storeSet pushedKey (show here.at)
    D.storeSet heldKey (show here.at)

-- | Of the settings here and in the gist, those changed later replace the others. They are only
-- | taken over at the start (`take`), and not while a game or practice runs, as the page starts
-- | afresh with them. Only the shared settings count, and a time later than now counts as now. If
-- | the gist still has the time held here, the difference is a change made here: it goes to the gist.
syncSettings :: App -> String -> Boolean -> Aff Unit
syncSettings app token take = do
  there <- unpack <$> get token T.gistSettings
  here <- liftEffect observeSettings
  now <- liftEffect D.nowMs
  held <- liftEffect (Number.fromString <$> D.storeGet heldKey "")
  let
    theirAt = M.lookup atKey there >>= Number.fromString
    theirs = M.delete atKey there
    differ = pack (comparable theirs) /= here.texts
  case theirAt of
    Just at | held == Just at && differ -> putSettings token here
    Just at | min at now >= here.at && differ -> liftEffect do
      -- (seen to for now, taken or not: else the gist would be asked at every look)
      D.storeSet pushedKey (show here.at)
      { running, training } <- Ref.read app.g
      watching <- Ref.read app.watching
      when (take && not (running || training || isJust watching)) do
        takeSettings theirs at
    Just at | min at now >= here.at -> liftEffect (D.storeSet pushedKey (show here.at))
    _ -> putSettings token here

