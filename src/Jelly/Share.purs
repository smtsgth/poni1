-- | Sharing between devices, through a secret gist (`FFI.Gist`). Records are merged. Weights are
-- | sent or received as chosen, one or several at a time, and the settings of a tab as a whole.
module Jelly.Share (wireShare) where

import Prelude

import Data.Array (any, delete, elem, filter, filterA, find, head, length, nubByEq, null, snoc, (..))
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Int (fromString)
import Data.Map as M
import Data.Maybe (fromMaybe, maybe)
import Data.Number as Number
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, Error, attempt, launchAff_, message)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import FFI.Browser (reload)
import FFI.Files as F
import FFI.Gist as Gist
import Jelly.App (App, follow)
import Jelly.Brains (brainsList, builtinId, fromFile, nextId, saveSlot, slots)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Practice (keep, useBrain)
import Jelly.Records as Records
import Jelly.Settings as S
import Jelly.Text as T
import Jelly.View (recordsTab, showTab, tabs)
import Jelly.Widgets (choose)
import Promise.Aff (toAffE)

-- | The token, typed once on each device and kept in its browser, and the bar under the tabs:
-- | it sends or receives the settings of the tab that is open, or merges weights and records.
wireShare :: App -> Effect Unit
wireShare app = do
  D.byId Id.shareToken >>= \el -> do
    D.storeGet tokenKey "" >>= D.setValue el
    D.onChange el (D.storeSet tokenKey)
  button Id.shareSync (syncRecords app >>> map T.synced)
  -- on the neural tab these two open a list of weights to choose from; elsewhere they are about
  -- the tab's settings
  D.byId Id.shareSend >>= \el -> D.onClick el (pressed el Send)
  D.byId Id.shareReceive >>= \el -> D.onClick el (pressed el Receive)
  D.onClickId Id.shareDelete (offerWeights app Delete)
  follow app openTab \tab -> do
    let settings = not (null (S.tabKeys tab)) || tab == neuralTab
    D.setTextId Id.shareWhat (T.shareOf tab)
    D.setHiddenId Id.shareSend (not settings)
    D.setHiddenId Id.shareReceive (not settings)
    D.setHiddenId Id.shareSync (tab /= recordsTab)
    D.setHiddenId Id.shareDelete (tab /= neuralTab)
    D.setHiddenId Id.sharePick true
    D.setTextId Id.shareMessage ""
  -- after received settings have started the page afresh: back to where that was asked for
  D.storeGet reopenKey "" >>= \s -> for_ (fromString s) \tab -> do
    D.storeRemove reopenKey
    showTab tab
    -- (after the bar has been drawn for that tab, which empties the message)
    D.after 100 (D.setTextId Id.shareMessage T.settingsReceived)
  where
  tokenKey = "gist-token"
  pressed el offer = openTab >>= \tab ->
    if tab == neuralTab then offerWeights app offer
    else run el \token -> if offer == Send then sendSettings token tab else receiveSettings token tab

-- | The number of the tab that is open.
openTab :: Effect Int
openTab = do
  open <- filterA (\k -> D.byId (Id.tabPanel k) >>= map not <<< D.isHidden) (0 .. (tabs - 1))
  pure (fromMaybe 0 (head open))

-- | Where the tab to come back to is noted.
reopenKey :: String
reopenKey = "share-reopen"

-- | A button that does something with the gist.
button :: String -> (String -> Aff String) -> Effect Unit
button id act = D.byId id >>= \el -> D.onClick el (run el act)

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
      list (map (\b -> { name: b.name, games: b.games }) own) [ m.name ] T.weightsSend sendWeights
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
          list (map (\b -> { name: b.name, games: b.games }) there) [] word act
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

-- | The tab of the neural CPU's weights.
neuralTab :: Int
neuralTab = 3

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
deviceName = D.storeGet key "" >>= case _ of
  "" -> do
    name <- show <$> randomInt 1 2000000000
    D.storeSet key name
    pure name
  name -> pure name
  where
  key = "device-id"

-- | Put this device's settings of one tab in the gist, in place of those that were there.
sendSettings :: String -> Int -> Aff String
sendSettings token tab = do
  there <- unpack <$> get token T.gistSettings
  texts <- liftEffect $ traverse (\k -> Tuple k <$> D.storeGet k "") (S.tabKeys tab)
  let
    others = M.filterKeys (\k -> not (elem k (S.tabKeys tab))) there
    -- (a setting as it is at first has nothing stored; the mark says the tab was sent)
    mine = M.filter (_ /= "") (M.fromFoldable texts)
  put token T.gistSettings (pack (M.insert (mark tab) "1" (M.union mine others)))
  pure T.settingsSent

-- | Take the settings of one tab from the gist and start the page afresh with them.
receiveSettings :: String -> Int -> Aff String
receiveSettings token tab = do
  there <- unpack <$> get token T.gistSettings
  if not (M.member (mark tab) there) then pure T.noSharedSettings
  else liftEffect do
    for_ (S.tabKeys tab) \k -> maybe (D.storeRemove k) (D.storeSet k) (M.lookup k there)
    D.storeSet reopenKey (show tab)
    reload
    pure T.syncing

-- | The name under which the gist notes that a tab's settings are there.
mark :: Int -> String
mark tab = "tab:" <> show tab
