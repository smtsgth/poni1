-- | The cards of the settings that are about the CPUs: how each strength of the ordinary ones
-- | plays, with the sets of settings kept for them, and the neural CPU's weights and learning
-- | (the work itself is in `Jelly.Practice` and `Jelly.Brains`).
module Jelly.CpuCards (wireCpus, wireNeural, chooseWeights, offerSeats) where

import Prelude

import Data.Array (filter, filterA, find, head, length, mapWithIndex, modifyAt, null, (!!), (..))
import Data.Foldable (for_)
import Data.Int (floor, fromString, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (log, log10e, pow)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import FFI.Files as F
import FFI.Worker (cores)
import Jelly.App (App, loadSets, seatsInPlay)
import Jelly.Brains (brainsList, builtinId, defaultName, deleteSlot, fromFile, newBrain, saveLearn, slots)
import Jelly.Config (Traits, brainNameMax, cpuSlots, gamesPerTen, gamesRange, gamesStart, imitateGamesMax, maxPlayers, maxWorkers, ordinaryTraits, practiceSizeMin, usualLevel)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Look (saidMs)
import Jelly.Players (Seat(..), cpuName, isOrdinary, seatChoice, seatChoices)
import Jelly.Practice (addBrain, endPractice, imitate, keep, offerWeights, practice, progress, useBrain)
import Jelly.Settings as S
import Jelly.Text as T
import Jelly.Widgets (buttonRow, choose, helpButton, hideBubble, plainButton, segment, showBubble, slider, sliderId)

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
  D.onClickId Id.cpuReset do
    lv <- Ref.read shown
    for_ (ordinaryTraits !! lv) \usual -> setStyle app lv (const usual)
    renderKnobs app lv
  where
  levels = 0 .. (length ordinaryTraits - 1)

-- | The buttons for the kept sets of settings, the name of the one chosen, and saving the
-- | settings in use to it or calling it up; `redraw` shows what was called up in the knobs.
wireCpuSlots :: App -> Effect Unit -> Effect Unit
wireCpuSlots app redraw = do
  host <- D.byId Id.cpuSlots
  name <- D.byId Id.cpuSlotName
  saver <- D.byId Id.cpuSave
  loader <- D.byId Id.cpuLoad
  D.setText saver T.save
  D.setText loader T.load
  buttons <- for (0 .. (cpuSlots - 1)) \k -> do
    button <- S.get (S.slotNameChoice k) >>= plainButton
    D.appendTo host button
    pure (Tuple k button)
  let
    press on = do
      for_ buttons \(Tuple k button) -> D.setPressed button (k == on)
      S.get (S.slotNameChoice on) >>= D.setValue name
      -- nothing to call up from a set never saved to
      S.hasStyles on >>= \kept -> D.setDisabled loader (not kept)
    -- say for a moment that it was done
    done button said plain = do
      D.setText button said
      D.after saidMs (D.setText button plain)
  g <- Ref.read app.g
  press g.styleSlot
  for_ buttons \(Tuple k button) -> D.onClick button do
    choose app S.slotChoice (\x -> _ { styleSlot = x }) k
    press k
  D.onClick saver do
    now <- Ref.read app.g
    S.save (S.stylesChoice now.styleSlot) now.styles
    D.setDisabled loader false
    offerSeats app
    -- seats that play by this set follow at once
    loadSets app
    done saver T.saved T.save
  D.onClick loader do
    now <- Ref.read app.g
    styles <- S.get (S.stylesChoice now.styleSlot)
    choose app S.currentStylesChoice (\x -> _ { styles = x }) styles
    redraw
    done loader T.loaded T.load
  D.onInput name \text -> do
    now <- Ref.read app.g
    S.save (S.slotNameChoice now.styleSlot) text
    title <- S.get (S.slotNameChoice now.styleSlot)
    for_ buttons \(Tuple k button) -> when (k == now.styleSlot) (D.setText button title)
    offerSeats app

-- | Fill the menu of who sits at each board (`Jelly.Setup` makes the menus): a person, the CPUs
-- | as they play now, and the ordinary ones as each set that has been saved to has them.
offerSeats :: App -> Effect Unit
offerSeats app = do
  g <- Ref.read app.g
  sets <- filterA S.hasStyles (0 .. (cpuSlots - 1))
  named <- for sets \k -> { set: Just k, name: _ } <$> S.get (S.slotNameChoice k)
  let
    plain = map (\c -> { value: seatChoice c.seat Nothing, label: c.label }) seatChoices
    kept = named >>= \s -> 0 .. (length ordinaryTraits - 1) <#> \lv ->
      { value: seatChoice (Cpu lv) s.set, label: T.cpu (T.cpuWithSet (cpuName lv) s.name) }
  for_ (mapWithIndex Tuple (seatsInPlay g)) \(Tuple i seat) -> do
    menu <- D.byId (Id.seatMenu i)
    D.setOptions menu (plain <> kept)
    -- say where the sets would be
    when (null sets) $ D.create "option" [ Tuple "disabled" "" ] T.noSets >>= D.appendTo menu
    let set = if isOrdinary seat then find (\k -> join (g.seatSets !! i) == Just k) sets else Nothing
    D.setValue menu (seatChoice seat set)

-- | The sliders of one strength, one for each of `Settings.knobs`.
renderKnobs :: App -> Int -> Effect Unit
renderKnobs app lv = do
  host <- D.byId Id.cpuKnobs
  D.clear host
  g <- Ref.read app.g
  for_ (g.styles !! lv) \tr -> for_ (ordinaryTraits !! lv) \usual -> for_ S.knobs \knob -> do
    row <- knobRow app lv tr usual knob
    D.appendTo host row
  D.setTextId Id.cpuReset (T.resetCpu (cpuName lv))
  showReset app lv

-- | One setting of the card: its name, a button that explains it and what sets it.
knobRow :: App -> Int -> Traits -> Traits -> S.Knob -> Effect D.Element
knobRow app lv tr usual knob = do
  row <- D.create "div" [ Tuple "class" "knob" ] ""
  title <- D.create "div" [] knob.words.name
  help <- helpButton knob.words
  D.appendTo title help
  -- what it is set to, and its buttons; the slider is below
  middle <- D.create "div" [ Tuple "class" "set" ] ""
  D.appendTo row title
  D.appendTo row middle
  let
    move x = setStyle app lv (knob.set x)
    -- the explanation shows while the setting is changed too, at the "?" so as not to hide it
    explain = showBubble help knob.words.hint
    withSlider = do
      value <- D.create "b" [] ""
      el <- D.create "input" [ Tuple "type" "range", Tuple "aria-label" knob.words.name ] ""
      D.appendTo middle value
      D.appendTo row el
      D.onHeldSlider el explain hideBubble
      pure { value, el }
  case knob.kind of
    S.Pick options -> picks middle explain options (knob.get tr) move
    S.Slide -> do
      { value, el } <- withSlider
      slider el value { range: knob.range, start: knob.get tr, say: knob.say, move }
    S.Optional off -> do
      { value, el } <- withSlider
      let isOff = knob.get tr == off
      -- the slider keeps its place while the setting is off, to be taken up again
      kept <- Ref.new (if isOff then knob.get usual else knob.get tr)
      slider el value { range: knob.range, start: if isOff then knob.get usual else knob.get tr, say: knob.say, move: \x -> Ref.write x kept *> move x }
      let
        shown on = do
          D.setDisabled el (not on)
          -- hidden while off, but keeping its room so that the buttons stay where they are
          D.setStyle value (if on then "" else "visibility:hidden")
      shown (not isOff)
      picks middle explain [ Tuple T.onName true, Tuple T.offName false ] (not isOff) \on -> do
        x <- Ref.read kept
        move (if on then x else off)
        shown on
  pure row
  where
  picks :: forall a. Eq a => D.Element -> Effect Unit -> Array (Tuple String a) -> a -> (a -> Effect Unit) -> Effect Unit
  picks middle explain options first act = do
    host <- D.create "span" [ Tuple "class" "pick" ] ""
    D.appendTo middle host
    void $ buttonRow host options (Just first) act
    D.onPress host explain hideBubble

-- | Change how one strength plays; games in progress follow at once.
setStyle :: App -> Int -> (Traits -> Traits) -> Effect Unit
setStyle app lv change = do
  g <- Ref.read app.g
  choose app S.currentStylesChoice (\x -> _ { styles = x }) (fromMaybe g.styles (modifyAt lv change g.styles))
  showReset app lv

-- | The way back shows only when there is something to undo.
showReset :: App -> Int -> Effect Unit
showReset app lv = do
  g <- Ref.read app.g
  D.setHiddenId Id.cpuReset (g.styles !! lv == ordinaryTraits !! lv)

-- ---- the neural CPU's card ----

wireNeural :: App -> Effect Unit
wireNeural app = do
  wireTrainer app
  wireSlots app
  wireFiles app

-- | The number of practice games at slider position `pos`: from 1 up, kept to two
-- | significant figures.
countAt :: Int -> Int
countAt pos =
  let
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
  sliderId Id.nnCountSlider Id.nnCountLabel
    { range: gamesRange, start: toNumber gamesStart, say: T.gameCount <<< countAt <<< round, move: \x -> Ref.write (countAt (round x)) games }
  -- a worker for each processor is what a machine can keep busy
  usual <- min maxWorkers <$> cores
  let atOnceSaved = S.atOnceChoice usual
  start <- S.get atOnceSaved
  atOnce <- Ref.new start
  sliderId Id.nnAtOnceSlider Id.nnAtOnceLabel
    { range: { lo: 1.0, hi: toNumber maxWorkers, step: 1.0 }
    , start: toNumber start
    , say: \x -> T.gamesAtOnce { usual, n: round x }
    , move: \x -> Ref.write (round x) atOnce *> S.save atOnceSaved (round x)
    }
  size <- Ref.new practiceSizeMin
  segment (map (\k -> Tuple (Id.nnPracticeSize k) k) (practiceSizeMin .. maxPlayers)) practiceSizeMin (_ `Ref.write` size)
  D.onClickId Id.nnTrain do
    -- the built-in weights stay as they are: practice goes to a copy of them
    m <- Ref.read app.brain
    when (m.id == builtinId) (copyBrain app)
    progress ""
    job <- { total: _, atOnce: _, players: _ } <$> Ref.read games <*> Ref.read atOnce <*> Ref.read size
    practice app job
  D.onClickId Id.nnImitate do
    progress ""
    job <- { total: _, atOnce: _ } <$> (min imitateGamesMax <$> Ref.read games) <*> Ref.read atOnce
    imitate app job
  for_ [ Id.nnStop, Id.nnLiveStop ] \id -> D.onClickId id (endPractice app T.practiceStopped)
  D.onClickId Id.nnReset $ unlessBuiltin app do
    keep app (\m -> (newBrain m.id m.name) { learn = m.learn })
    progress T.learningReset

-- | The built-in weights are never changed.
unlessBuiltin :: App -> Effect Unit -> Effect Unit
unlessBuiltin app act = Ref.read app.brain >>= \m -> when (m.id /= builtinId) act

-- | The list of saved weights: switch, rename, add, copy, delete.
wireSlots :: App -> Effect Unit
wireSlots app = do
  D.byId Id.nnSlot >>= \el -> D.onChange el \v -> for_ (fromString v) (useBrain app)
  D.byId Id.nnName >>= \el -> do
    D.setAttr el "maxlength" (show brainNameMax)
    D.onChange el \v -> keep app (_ { name = if v == "" then T.newWeights else v }) *> offerWeights app
  D.onClickId Id.nnNew $ addBrain app \id -> newBrain id (defaultName id)
  D.onClickId Id.nnCopy (copyBrain app)
  D.onClickId Id.nnDelete $ unlessBuiltin app do
    m <- Ref.read app.brain
    deleteSlot m.id
    -- (a later brain may get the same number)
    chooseWeights app (map \w -> if w == Just m.id then Nothing else w)
    rest <- slots
    -- the first stored brain, or the built-in one when none is left
    for_ (head (filter (\s -> s.id /= builtinId) rest <> rest)) \s -> useBrain app s.id
    progress T.deleted

-- | Save a copy of the brain in use, under a new number, and switch to it.
copyBrain :: App -> Effect Unit
copyBrain app = do
  m <- Ref.read app.brain
  addBrain app \id -> m { id = id, name = T.copyOf m.name }

-- | The name of the files that keep all the weights.
backupName :: String
backupName = "ponijelly-brains"

-- | Weight files: JSON or safetensors, one brain or all the saved ones; reading tells them apart.
wireFiles :: App -> Effect Unit
wireFiles app = do
  safe <- Ref.new false
  segment [ Tuple Id.nnJson false, Tuple Id.nnSafetensors true ] false (_ `Ref.write` safe)
  D.onClickId Id.nnSave do
    m <- Ref.read app.brain
    download safe m.name (F.brainJson m) (F.brainBytes m)
    progress (T.savedFile m.name)
  D.onClickId Id.nnSaveAll do
    all' <- brainsList
    download safe backupName (F.brainsJson all') (F.brainsBytes all')
    progress T.savedAll
  D.onClickId Id.nnLoad $ F.pickBrains \found -> case fromFile found of
    [] -> progress T.noWeightsInFile
    brains -> do
      for_ brains \b -> addBrain app \id ->
        { id, name: if b.name == "" then defaultName id else b.name, net: b.net, games: b.games, learn: false }
      progress (T.loadedWeights (length brains))

-- | Hand over a file in the chosen form (`safe`: safetensors, else JSON).
download :: Ref Boolean -> String -> String -> F.Bytes -> Effect Unit
download safe name json bytes = Ref.read safe >>=
  if _ then F.downloadBytes (name <> ".safetensors") bytes else F.download (name <> ".json") json

-- | Change which weights the seats have chosen (from the next game on).
chooseWeights :: App -> (Array (Maybe Int) -> Array (Maybe Int)) -> Effect Unit
chooseWeights app change = do
  g <- Ref.read app.g
  choose app S.weightsChoice (\x -> _ { weights = x }) (change g.weights)
