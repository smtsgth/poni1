-- | The cards of the settings that are about the CPUs: how each strength of the ordinary ones
-- | plays, with the sets of settings kept for them, and the neural CPU's weights and learning
-- | (the work itself is in `Jelly.Practice` and `Jelly.Brains`); and the menus of the seats that
-- | offer what is kept on these cards. What the cards and menus show follows the state by itself
-- | (`App.follow`).
module Jelly.CpuCards (wireCpus, wireNeural, wireSeatMenus, chooseWeights) where

import Prelude

import Data.Array (elem, take, any, cons, filter, find, head, length, null, (!!), (..))
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (floor, fromString, round, toNumber)
import Data.Maybe (fromMaybe, Maybe(..), maybe)
import Data.Number (log, log10e, pow)
import Data.String (Pattern(..), stripPrefix)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import FFI.Files as F
import FFI.Worker (cores)
import Jelly.App (App, G, follow, loadSets, seatsInPlay)
import Jelly.Brains (Slot, openBrain, brainsList, builtinId, defaultName, deleteSlot, fromFile, newBrain, saveLearn, slots)
import Jelly.Config (Traits, brainNameMax, cpuSlotNameMax, cpuSlots, gamesPerTen, gamesRange, gamesStart, imitateGamesMax, maxPlayers, maxWorkers, rivalSlotsMax, neuralLevel, ordinaryTraits, practiceSizeMin, usualLevel, strongLevel)
import Jelly.Core (changeAt)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Look (saidMs)
import Jelly.AI as AI
import Jelly.Players (Seat(..), cpuName, isOrdinary, parseChoice, seatChoice, seatChoices)
import Jelly.Train (Rival(..))
import Jelly.Practice (addBrain, endPractice, imitate, keep, practice, progress, useBrain)
import Jelly.Settings as S
import Jelly.Text as T
import Jelly.Widgets (adjust, buttonRow, choose, helpButton, hideBubble, plainButton, segment, showBubble, slider, wholeRange, wholeSliderId)

-- ---- the ordinary CPUs' card ----

-- | A button for each strength, and the sliders and the way back for the one that is pressed.
wireCpus :: App -> Effect Unit
wireCpus app = do
  shown <- Ref.new usualLevel
  for_ levels \lv -> D.setTextId (Id.cpuButton lv) (cpuName lv)
  segment (map (\lv -> Tuple (Id.cpuButton lv) lv) levels) usualLevel \lv -> do
    Ref.write lv shown
    renderKnobs app lv
  renderKnobs app usualLevel
  D.onAnyInput hideBubble
  wireCpuSlots app (Ref.read shown >>= renderKnobs app)
  -- the way back shows only when there is something to undo
  follow app
    (Ref.read shown >>= \lv -> { lv, changed: _ } <<< (\g -> g.styles !! lv /= ordinaryTraits !! lv) <$> Ref.read app.g)
    \{ lv, changed } -> do
      D.setTextId Id.cpuReset (T.resetCpu (cpuName lv))
      D.setHiddenId Id.cpuReset (not changed)
  D.onClickId Id.cpuReset do
    lv <- Ref.read shown
    for_ (ordinaryTraits !! lv) \usual -> setStyle app lv (const usual)
    renderKnobs app lv

-- | The strengths that have a button and settings of their own.
levels :: Array Int
levels = 0 .. (length ordinaryTraits - 1)

-- | The buttons for the kept sets of settings, the name of the one chosen, and saving the
-- | settings in use to it or calling it up; `redraw` shows what was called up in the knobs.
wireCpuSlots :: App -> Effect Unit -> Effect Unit
wireCpuSlots app redraw = do
  host <- D.byId Id.cpuSlots
  name <- D.byId Id.cpuSlotName
  saver <- D.byId Id.cpuSave
  loader <- D.byId Id.cpuLoad
  -- the parts that stand on the page already get their words, and a button is made for each set
  D.setAttr name "maxlength" (show cpuSlotNameMax)
  D.setText saver T.save
  D.setText loader T.load
  buttons <- for (0 .. (cpuSlots - 1)) \k -> do
    button <- plainButton ""
    D.appendTo host button
    pure (Tuple k button)
  let
    chosen = _.styleSlot <$> Ref.read app.g
    -- say for a moment that it was done
    done button said plain = do
      D.setText button said
      D.after saidMs (D.setText button plain)
  follow app chosen \slot -> do
    for_ buttons \(Tuple k button) -> D.setPressed button (k == slot)
    -- (not each time the name changes: it is being typed here then)
    S.get (S.slotNameChoice slot) >>= D.setValue name
  for_ buttons \(Tuple k button) -> do
    follow app (S.get (S.slotNameChoice k)) (D.setText button)
    D.onClick button (choose @"styleSlot" app S.slotChoice k)
  -- nothing to call up from a set never saved to
  follow app (chosen >>= S.hasStyles) (D.setDisabled loader <<< not)
  D.onClick saver do
    now <- Ref.read app.g
    S.save (S.stylesChoice now.styleSlot) now.styles
    -- seats that play by this set follow at once
    loadSets app
    done saver T.saved T.save
  D.onClick loader do
    styles <- chosen >>= S.get <<< S.stylesChoice
    choose @"styles" app S.currentStylesChoice styles
    redraw
    done loader T.loaded T.load
  D.onInput name \text -> do
    slot <- chosen
    S.save (S.slotNameChoice slot) text

-- | The sliders of one strength, one for each of `Settings.knobs`.
renderKnobs :: App -> Int -> Effect Unit
renderKnobs app lv = do
  host <- D.byId Id.cpuKnobs
  D.clear host
  g <- Ref.read app.g
  for_ (g.styles !! lv) \tr -> for_ (ordinaryTraits !! lv) \usual -> for_ S.knobs (addKnob app host lv tr usual)

-- | Add one setting to the card: its name, a button that explains it, what it is set to with its
-- | buttons, and its slider below. `tr` is how the strength plays now, `usual` how it did at first.
addKnob :: App -> D.Element -> Int -> Traits -> Traits -> S.Knob -> Effect Unit
addKnob app host lv tr usual knob = do
  row <- D.addNew host "div" [ Tuple "class" "knob" ] ""
  title <- D.addNew row "div" [] knob.words.name
  help <- helpButton knob.words
  D.appendTo title help
  middle <- D.addNew row "div" [ Tuple "class" "set" ] ""
  let
    now = knob.get tr
    move x = setStyle app lv (knob.set x)
    -- the explanation shows while the setting is changed too, at the "?" so as not to hide it
    explain = showBubble help knob.words.hint
    addSlider start act = do
      value <- D.addNew middle "b" [] ""
      el <- D.addNew row "input" [ Tuple "type" "range", Tuple "aria-label" knob.words.name ] ""
      D.onHeldSlider el explain hideBubble
      slider el value { range: knob.range, start, say: knob.say, move: act }
      pure { value, el }
  case knob.kind of
    S.Pick options -> addPicks middle explain options now move
    S.Slide -> void $ addSlider now move
    S.Optional off -> do
      let start = if now == off then knob.get usual else now
      -- the slider keeps its place while the setting is off, to be taken up again
      kept <- Ref.new start
      { value, el } <- addSlider start \x -> Ref.write x kept *> move x
      let
        shown on = do
          D.setDisabled el (not on)
          -- hidden while off, but keeping its room so that the buttons stay where they are
          D.setStyle value (if on then "" else "visibility:hidden")
      shown (now /= off)
      addPicks middle explain [ Tuple T.onName true, Tuple T.offName false ] (now /= off) \on -> do
        x <- Ref.read kept
        move (if on then x else off)
        shown on

-- | Add the buttons of a setting, which also show its explanation while one is held.
addPicks :: forall a. Eq a => D.Element -> Effect Unit -> Array (Tuple String a) -> a -> (a -> Effect Unit) -> Effect Unit
addPicks middle explain options first act = do
  host <- D.addNew middle "span" [ Tuple "class" "pick" ] ""
  void $ buttonRow host options (Just first) act
  D.onPress host explain hideBubble

-- | Change how one strength plays; games in progress follow at once.
setStyle :: App -> Int -> (Traits -> Traits) -> Effect Unit
setStyle app lv change = adjust @"styles" app S.currentStylesChoice (changeAt lv change)

-- ---- the neural CPU's card ----

-- | Connect the neural CPU's card: learning and practice, the list of weights, and files.
wireNeural :: App -> Effect Unit
wireNeural app = do
  wireTrainer app
  wireSlots app
  wireFiles app
  followBrain app

-- | Show the weights in use on their card and the state of its buttons; while practice runs,
-- | what must not be used meanwhile is hidden.
followBrain :: App -> Effect Unit
followBrain app = follow app look \{ id: current, name, games, learn, training, stored } -> do
  D.setTextId Id.nnStat (T.learnedGames games)
  -- the built-in weights are never changed, so what would change them is off or hidden
  let fixed = current == builtinId
  D.setPressedId Id.nnLearn learn
  D.setTextId Id.nnLearn (T.learnButton { fixed, learn })
  -- the saved brains (one nobody has saved yet still appears), the one in use, and its name
  let saved = if any (\s -> s.id == current) stored then stored else stored <> [ { id: current, name, games, refused: false } ]
  sel <- D.byId Id.nnSlot
  D.setOptions sel (map (\s -> { value: show s.id, label: if s.refused then T.slotRefused s.name else T.slotChoice s.name s.games }) saved)
  D.setValue sel (show current)
  D.byId Id.nnName >>= (_ `D.setValue` name)
  -- during practice only stopping it is offered; the built-in weights have no name to change and
  -- cannot be deleted or reset
  for_ [ Id.nnSlot, Id.nnNew, Id.nnCopy, Id.nnFiles, Id.shareBar, Id.nnTrain, Id.nnImitate, Id.nnCount, Id.nnAtOnce, Id.nnPracticeSizes, Id.nnRivals, Id.nnRivalSlots ] \id -> D.setHiddenId id training
  for_ [ Id.nnName, Id.nnDelete, Id.nnReset ] \id -> D.setHiddenId id (training || fixed)
  for_ [ Id.nnLive, Id.nnStop ] \id -> D.setHiddenId id (not training)
  where
  look = do
    m <- Ref.read app.brain
    { training } <- Ref.read app.g
    { id: m.id, name: m.name, games: m.games, learn: m.learn, training, stored: _ } <$> slots

-- | The number of practice games at slider position `pos`: from 1 up, kept to two
-- | significant figures.
countAt :: Int -> Int
countAt pos =
  let
    -- the slider goes by powers of ten, `gamesPerTen` positions for each; `mag` is what the second
    -- figure stands for (the tiny addition keeps 10, 100 … from being taken for just under)
    x = pow 10.0 (toNumber pos / gamesPerTen)
    mag = pow 10.0 (toNumber (max 0 (floor (log x * log10e + 1.0e-9) - 1)))
  in
    max 1 (round (toNumber (round (x / mag)) * mag))

-- | Learning on or off, how many practice games, how many of them side by side and how many
-- | CPUs play each, the buttons that start practice (self-play or imitation) and stop it, and reset.
wireTrainer :: App -> Effect Unit
wireTrainer app = do
  D.onClickId Id.nnLearn $ unlessBuiltin app do
    m <- Ref.read app.brain
    saveLearn (not m.learn)
    keep app (_ { learn = not m.learn })
  games <- Ref.new (countAt gamesStart)
  let
    -- the one slider counts for both kinds of practice; imitation stops at its own limit
    sayGames n = if n > imitateGamesMax then T.gameCountCapped { n, max: imitateGamesMax } else T.gameCount n
  wholeSliderId Id.nnCountSlider Id.nnCountLabel
    { range: gamesRange, start: gamesStart, say: sayGames <<< countAt, move: \pos -> Ref.write (countAt pos) games }
  -- a worker for each processor is what a machine can keep busy
  usual <- min maxWorkers <$> cores
  let atOnceSaved = S.atOnceChoice usual
  start <- S.get atOnceSaved
  atOnce <- Ref.new start
  wholeSliderId Id.nnAtOnceSlider Id.nnAtOnceLabel
    { range: wholeRange 1 maxWorkers
    , start
    , say: \n -> T.gamesAtOnce { usual, n }
    , move: \n -> Ref.write n atOnce *> S.save atOnceSaved n
    }
  size <- Ref.new practiceSizeMin
  segment (map (\k -> Tuple (Id.nnPracticeSize k) k) (practiceSizeMin .. maxPlayers)) practiceSizeMin (_ `Ref.write` size)
  wireRivals app
  -- self-play, and imitating the teacher (which makes weights of its own to begin with)
  D.onClickId Id.nnTrain do
    -- the built-in weights stay as they are: practice goes to a copy of them, and does not start
    -- unless the copy is saved
    m <- Ref.read app.brain
    copied <- if m.id == builtinId then copyBrain app else pure true
    when copied do
      progress ""
      players <- Ref.read size
      rivals <- chosenRivals app (players - 1)
      job <- { total: _, atOnce: _, rivals } <$> Ref.read games <*> Ref.read atOnce
      practice app job
  D.onClickId Id.nnImitate do
    progress ""
    job <- { total: _, atOnce: _ } <$> (min imitateGamesMax <$> Ref.read games) <*> Ref.read atOnce
    imitate app job
  -- stopping, from the settings or from the side panel, and forgetting all that was learned
  for_ [ Id.nnStop, Id.nnLiveStop ] \id -> D.onClickId id (endPractice app T.practiceStopped)
  D.onClickId Id.nnReset $ unlessBuiltin app do
    keep app (\m -> (newBrain m.id m.name) { learn = m.learn })
    progress T.learningReset

-- ---- who practice is against ----

-- | Besides a seat's values ("c2", "c2/0") a slot of rivals can hold the learner itself,
-- | stored weights ("w" and their number) or any of those not named in another slot.
itselfValue :: String
itselfValue = "self"

randomValue :: String
randomValue = "random"

-- | Make the slots of rivals, keep their menus filled, show as many as are wanted, and store
-- | what is chosen.
wireRivals :: App -> Effect Unit
wireRivals app = do
  box <- D.byId Id.nnRivals
  for_ (1 .. rivalSlotsMax) \i -> do
    label <- D.addNew box "label" [ Tuple "id" (Id.rivalBox i) ] (T.rivalSlot i)
    void $ D.addNew label "select" [ Tuple "id" (Id.rivalMenu i) ] ""
  let
    shown n = for_ (1 .. rivalSlotsMax) \i -> D.setHiddenId (Id.rivalBox i) (i > n)
  start <- S.get S.rivalCountChoice
  shown start
  wholeSliderId Id.nnRivalCountSlider Id.nnRivalCountLabel
    { range: wholeRange 1 rivalSlotsMax
    , start
    , say: T.rivalCount
    , move: \n -> shown n *> S.save S.rivalCountChoice n
    }
  follow app look \{ sets, stored } -> do
    chosen <- S.get S.rivalsChoice
    let
      options = [ { value: randomValue, label: T.rivalRandom } ] <> rivalOptions sets stored
    for_ (1 .. rivalSlotsMax) \i -> do
      menu <- D.byId (Id.rivalMenu i)
      D.setOptions menu options
      -- at first the first slot is the learner itself and the others are drawn at random
      let usual = if i == 1 then itselfValue else randomValue
      let value = fromMaybe usual (chosen !! (i - 1))
      -- (so is a slot whose choice is gone)
      D.setValue menu (if any (\o -> o.value == value) options then value else usual)
  for_ (1 .. rivalSlotsMax) \i -> D.byId (Id.rivalMenu i) >>= \el -> D.onChange el \_ ->
    slotValues >>= S.save S.rivalsChoice
  where
  look = { sets: _, stored: _ } <$> S.savedSets <*> slots

-- | What the slots' menus hold.
slotValues :: Effect (Array String)
slotValues = for (1 .. rivalSlotsMax) \i -> D.byId (Id.rivalMenu i) >>= D.getValue

-- | Everyone who can be a rival.
rivalOptions :: Array { set :: Int, name :: String } -> Array Slot -> Array { value :: String, label :: String }
rivalOptions sets stored =
  [ { value: itselfValue, label: T.rivalItself } ]
    <> map (\c -> { value: seatChoice c.seat Nothing, label: c.label }) (filter (\c -> c.seat /= Human && c.seat /= Cpu neuralLevel) seatChoices)
    <> (sets >>= \s -> filter (_ <= strongLevel) levels <#> \lv ->
          { value: seatChoice (Cpu lv) (Just s.set), label: T.cpu (T.cpuWithSet (cpuName lv) s.name) })
    <> map (\w -> { value: "w" <> show w.id, label: T.rivalWeights (T.slotChoice w.name w.games) }) (filter (\w -> not w.refused) stored)

-- | Who takes the `seats` rival seats of each game: the slots in use by turns, as the games go.
-- | A random slot draws anew each time from those that no slot names.
chosenRivals :: App -> Int -> Effect (Int -> Effect (Array Rival))
chosenRivals app seats = do
  used <- S.get S.rivalCountChoice
  values <- take used <$> slotValues
  options <- rivalOptions <$> S.savedSets <*> slots
  let
    pool = filter (\v -> not (elem v values)) (map _.value options)
    rival value
      | value == randomValue = do
          k <- randomInt 0 (max 0 (length pool - 1))
          oneRival app (fromMaybe itselfValue (pool !! k))
      | otherwise = oneRival app value
  pure \game -> for (1 .. seats) \seat ->
    rival (fromMaybe itselfValue (values !! ((game * seats + seat - 1) `mod` max 1 (length values))))

-- | The rival a menu value stands for.
oneRival :: App -> String -> Effect Rival
oneRival app value = do
  g <- Ref.read app.g
  card <- Ref.read app.brain
  case stripPrefix (Pattern "w") value >>= fromString of
    -- (the weights on the card are the learner; the built-in ones are never taught)
    Just id
      | id == card.id -> pure Itself
      | otherwise -> maybe Itself (\m -> Weighted { id, net: m.net, learns: id /= builtinId }) <$> openBrain id
    Nothing -> case parseChoice value of
      Just { seat: Cpu lv, set } -> do
        styles <- maybe (pure g.styles) (S.get <<< S.stylesChoice) set
        pure (Hand { lv, traits: AI.traits styles lv, style: g.style })
      _ -> pure Itself

-- | The built-in weights are never changed.
unlessBuiltin :: App -> Effect Unit -> Effect Unit
unlessBuiltin app act = Ref.read app.brain >>= \m -> when (m.id /= builtinId) act

-- | The list of saved weights: switch, rename, add, copy, delete.
wireSlots :: App -> Effect Unit
wireSlots app = do
  D.byId Id.nnSlot >>= \el -> D.onChange el \v -> for_ (fromString v) \id -> do
    refused <- isRefused id
    -- one that cannot be read is shown so that it can be deleted, but it is not put to use
    if refused then do
      D.setHiddenId Id.nnDelete false
      progress T.unreadableBrain
    else useBrain app id
  D.byId Id.nnName >>= \el -> do
    D.setAttr el "maxlength" (show brainNameMax)
    D.onChange el \v -> do
      let name = if v == "" then T.newWeights else v
      keep app (_ { name = name })
      -- (if that was its name already, nothing changes and nothing is drawn)
      D.setValue el name
  D.onClickId Id.nnNew $ void $ addBrain app \id -> newBrain id (defaultName id)
  D.onClickId Id.nnCopy (void (copyBrain app))
  D.onClickId Id.nnDelete do
    shown <- D.byId Id.nnSlot >>= D.getValue
    cur <- Ref.read app.brain
    -- the one chosen in the menu is deleted if it cannot be read; otherwise the brain in use
    unreadable <- maybe (pure false) isRefused (fromString shown)
    let target = if unreadable then fromMaybe cur.id (fromString shown) else cur.id
    unless (target == builtinId) do
      removeBrain app target
      -- the brain in use goes when it is deleted: the first usable stored brain, or the built-in one
      when (target == cur.id) do
        rest <- slots
        let usable = filter (\s -> not s.refused) rest
        for_ (head (filter (\s -> s.id /= builtinId) usable <> usable)) \s -> useBrain app s.id
      progress T.deleted

-- | Whether the stored brain with this number cannot be used (it is listed as refused).
isRefused :: Int -> Effect Boolean
isRefused id = any (\s -> s.id == id && s.refused) <$> slots

-- | Delete a stored brain, and let the seats that chose it choose nothing.
removeBrain :: App -> Int -> Effect Unit
removeBrain app id = do
  deleteSlot id
  -- (a later brain may get the same number)
  chooseWeights app (map \w -> if w == Just id then Nothing else w)

-- | Save a copy of the brain in use, under a new number, and switch to it if it is saved. Gives
-- | whether it was saved.
copyBrain :: App -> Effect Boolean
copyBrain app = do
  m <- Ref.read app.brain
  addBrain app \id -> m { id = id, name = T.copyOf m.name }

-- | Weight files: JSON or safetensors, one brain or all the saved ones; reading tells them apart.
wireFiles :: App -> Effect Unit
wireFiles app = do
  form <- Ref.new AsJson
  -- the form that is chosen holds for both ways of saving
  segment [ Tuple Id.nnJson AsJson, Tuple Id.nnSafetensors (AsSafetensors false), Tuple Id.nnSafetensors64 (AsSafetensors true) ] AsJson (_ `Ref.write` form)
  D.onClickId Id.nnSave do
    m <- Ref.read app.brain
    download form m.name (F.brainJson m) (\wide -> F.brainBytes wide m)
    progress (T.savedFile m.name)
  D.onClickId Id.nnSaveAll do
    all' <- brainsList
    download form T.backupName (F.brainsJson all') (\wide -> F.brainsBytes wide all')
    progress T.savedAll
  -- each brain that is read gets a number of its own here, so nothing is written over; they do not
  -- learn until that is switched on
  D.onClickId Id.nnLoad $ F.pickBrains \found -> case fromFile found of
    [] -> progress T.noWeightsInFile
    brains -> do
      saved <- for brains \b -> addBrain app \id ->
        { id, name: if b.name == "" then defaultName id else b.name, net: b.net, games: b.games, learn: false }
      progress (T.loadedWeights (length (filter identity saved)))

-- | The forms a weight file can be saved in: JSON, or safetensors in 64-bit numbers (true) or
-- | 32-bit ones.
data FileForm = AsJson | AsSafetensors Boolean

derive instance Eq FileForm

-- | Hand over a file in the chosen form.
download :: Ref FileForm -> String -> String -> (Boolean -> F.Bytes) -> Effect Unit
download form name json bytes = Ref.read form >>= case _ of
  AsJson -> F.download (name <> ".json") json
  AsSafetensors wide -> F.downloadBytes (name <> ".safetensors") (bytes wide)

-- | Change which weights the seats have chosen (from the next game on).
chooseWeights :: App -> (Array (Maybe Int) -> Array (Maybe Int)) -> Effect Unit
chooseWeights app = adjust @"weights" app S.weightsChoice

-- ---- the menus of the seats ----

-- | Keep the menus of the seats filled (`Jelly.Setup` makes them, and must have set that up
-- | before).
wireSeatMenus :: App -> Effect Unit
wireSeatMenus app = do
  -- who sits there: a person, the CPUs as they play now, and the ordinary ones as each set
  -- that has been saved to has them
  follow app (withSeats \g -> { sets: g.seatSets, saved: _ } <$> S.savedSets) \{ seats, more: { sets, saved } } -> do
    let
      plain = map (\c -> { value: seatChoice c.seat Nothing, label: c.label }) seatChoices
      kept = saved >>= \s -> levels <#> \lv ->
        { value: seatChoice (Cpu lv) (Just s.set), label: T.cpu (T.cpuWithSet (cpuName lv) s.name) }
    forWithIndex_ seats \i seat -> do
      menu <- D.byId (Id.seatMenu i)
      D.setOptions menu (plain <> kept)
      -- say where the sets would be
      when (null saved) $ void $ D.addNew menu "option" [ Tuple "disabled" "" ] T.noSets
      let set = if isOrdinary seat then find (\k -> join (sets !! i) == Just k) (map _.set saved) else Nothing
      D.setValue menu (seatChoice seat set)
  -- the weights of a neural CPU. The first choice is to go by the card, whatever weights it holds
  follow app (withSeats \g -> cardAndStored g.weights) \{ seats, more: { chosen, card, stored } } -> do
    let
      -- the card's own weights may have played more games than were last stored
      games s = if s.id == card.id then card.games else s.games
      options = cons { value: "", label: T.weightsOnCard card.name card.games }
        (map (\s -> { value: show s.id, label: T.slotChoice s.name (games s) }) stored)
    forWithIndex_ seats \i seat -> when (seat == Cpu neuralLevel) do
      menu <- D.byId (Id.seatWeights i)
      D.setOptions menu options
      D.setValue menu (maybe "" (show <<< _.id) (find (\s -> join (chosen !! i) == Just s.id) stored))
  where
  -- the seats always count: when they change, their menus are made anew, empty
  withSeats :: forall a. (G -> Effect a) -> Effect { seats :: Array Seat, more :: a }
  withSeats look = Ref.read app.g >>= \g -> { seats: seatsInPlay g, more: _ } <$> look g
  cardAndStored chosen = do
    m <- Ref.read app.brain
    -- (those that cannot be read are not to be chosen)
    { chosen, card: { id: m.id, name: m.name, games: m.games }, stored: _ } <$> (filter (\s -> not s.refused) <$> slots)
