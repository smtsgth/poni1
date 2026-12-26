-- | The controls of the page: the setup screen, the side panel and the cards of the CPUs.
-- | (The keys that play the game are in `Jelly.Input`.) The buttons, sliders and menus are in
-- | `src/page.html`; this module finds each by its id (`Jelly.Ids`) and connects it. A choice is
-- | put into the game's state (`app.g`), saved (`Jelly.Settings`) and shown.
module Jelly.Setup (wireControls, renderSetup) where

import Prelude

import Data.Array (elem, filter, head, length, mapWithIndex, modifyAt, null, updateAt, zip, (!!), (..))
import Data.Foldable (for_, traverse_)
import Data.Int (floor, fromString, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number (log, log10e, pow)
import Data.Number as Number
import Data.Number.Format (toString)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import FFI.Files as F
import Jelly.App (App, G, applyTile, draw, seatsInPlay)
import Jelly.Backgrounds (names, setPage)
import Jelly.Brains (brainsList, builtinId, defaultName, deleteSlot, fromFile, learnSetting, nameMax, newBrain, saveLearn, slots)
import Jelly.Config (Range, Traits, alarmRange, chainCounts, cpuSlots, fallRange, maxMinChain, maxPlayers, neuralLevel, noMinChain, ordinaryTraits, popRange, replaySpeeds, thinkBest, thinkLight, usualLevel, volumeRange, waitRange)
import Jelly.Dom as D
import Jelly.Game (build, start, togglePause, watch)
import Jelly.Ids as Id
import Jelly.Look (tiles)
import Jelly.Music as Music
import Jelly.Players (Seat(..), controlsHelp, cpuName, parseSeat, playerName, seatChoices, seatCode)
import Jelly.Practice (endPractice, freshId, imitate, keep, offerWeights, practice, progress, renderBrain, useBrain, useNew)
import Jelly.Records as Records
import Jelly.Settings (Settings)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.SoundMix (volumeTest)
import Jelly.Text as T
import Jelly.View (Panel(..), placeSettings, recordsTab, showPanel, showTab, tabs)

-- | Connect everything.
wireControls :: App -> Settings -> Effect Unit
wireControls app set = do
  g <- Ref.read app.g
  wireSetup app g
  wireSpeeds app g
  wireBackgrounds app g
  wireSound app set
  wireCpus app
  wireTrainer app
  wireSlots app
  wireFiles app

-- ---- helpers ----

-- | Put a choice into the game's state and save it.
choose :: forall a. App -> S.Choice a -> (a -> G -> G) -> a -> Effect Unit
choose app choice put x = Ref.modify_ (put x) app.g *> S.save choice x

-- | Buttons of which one is pressed, each with the value it stands for; `act` is given the
-- | value of the button that is clicked.
segment :: forall a. Eq a => Array (Tuple String a) -> a -> (a -> Effect Unit) -> Effect Unit
segment buttons first act = do
  press first
  for_ buttons \(Tuple id x) -> D.onClickId id (press x *> act x)
  where
  press v = for_ buttons \(Tuple id x) -> D.setPressedId id (x == v)

-- | What a slider offers, where it stands at first, how the label beside it says that, and
-- | what a move does.
type Slider = { range :: Range, start :: Number, say :: Number -> String, move :: Number -> Effect Unit }

-- | Connect a slider and its label, two elements of the page.
slider :: D.Element -> D.Element -> Slider -> Effect Unit
slider el label s = do
  setRange el s.range s.start
  D.setText label (s.say s.start)
  D.onInput el \v -> for_ (Number.fromString v) \x -> s.move x *> D.setText label (s.say x)

-- | The same, by their ids.
sliderId :: String -> String -> Slider -> Effect Unit
sliderId id labelId s = do
  el <- D.byId id
  label <- D.byId labelId
  slider el label s

-- | Give a slider its limits and its value (in this order, or the browser would clamp it).
setRange :: D.Element -> Range -> Number -> Effect Unit
setRange el range start = do
  for_ [ Tuple "min" range.lo, Tuple "max" range.hi, Tuple "step" range.step ] \(Tuple name x) -> D.setAttr el name (toString x)
  D.setValue el (toString start)

-- | A menu: its choices, the one in force, and what a change does.
menu :: String -> Array { value :: String, label :: String } -> String -> (String -> Effect Unit) -> Effect Unit
menu id options current act = do
  el <- D.byId id
  D.setOptions el options
  D.setValue el current
  D.onChange el act

-- ---- the setup screen ----

-- | The number of players, 連鎖縛り, and the buttons that start a game or leave it.
wireSetup :: App -> G -> Effect Unit
wireSetup app g = do
  segment (map (\n -> Tuple (Id.playersButton n) n) (1 .. maxPlayers)) g.players \n -> do
    choose app S.playersChoice (\x -> _ { players = x }) n
    renderSetup app
    build app
  menu Id.minChain (map (\n -> { value: show n, label: if n == noMinChain then T.noRule else T.ruleChoice n }) (noMinChain .. maxMinChain)) (show g.minChain) \v ->
    for_ (fromString v) \n -> do
      choose app S.minChainChoice (\x -> _ { minChain = x }) n
      renderNotes app
  for_ [ Id.start, Id.again ] \id -> D.onClickId id (start app)
  for_ [ Id.back, Id.menu, Id.quit ] \id -> D.onClickId id (showSetup app)
  for_ (0 .. (tabs - 1)) \k -> D.onClickId (Id.tabButton k) (showTab k)
  wireRecords app
  for_ [ Id.pause, Id.resume ] \id -> D.onClickId id (togglePause app)

-- | Show a seat menu per player, the controls line, what 連鎖縛り does, and the weights in use.
renderSetup :: App -> Effect Unit
renderSetup app = do
  seats <- seatsInPlay <$> Ref.read app.g
  host <- D.byId Id.seats
  D.clear host
  for_ (zip (0 .. (length seats - 1)) seats) \(Tuple i seat) -> do
    row <- D.create "div" [ Tuple "class" "slot" ] ""
    D.create "span" [] (playerName i) >>= D.appendTo row
    menus <- D.create "div" [ Tuple "class" "seat" ] ""
    D.appendTo row menus
    who <- D.create "select" [ Tuple "data-i" (show i), Tuple "aria-label" (playerName i) ] ""
    D.setOptions who (map (\c -> { value: seatCode c.seat, label: c.label }) seatChoices)
    D.setValue who (seatCode seat)
    D.onChange who \v -> for_ (parseSeat v) (setSeat app i)
    D.appendTo menus who
    when (seat == Cpu neuralLevel) do
      weights <- D.create "select" [ Tuple "id" (Id.seatWeights i), Tuple "aria-label" (T.weightsFor (playerName i)) ] ""
      D.onChange weights \v -> chooseWeights app (mapWithIndex \k w -> if k == i then fromString v else w) *> build app
      D.appendTo menus weights
    D.appendTo host row
  D.setTextId Id.controlsLine (controlsHelp seats)
  renderNotes app
  renderBrain app
  offerWeights app

-- | Change who sits at board `i`.
setSeat :: App -> Int -> Seat -> Effect Unit
setSeat app i seat = do
  g <- Ref.read app.g
  choose app S.seatsChoice (\x -> _ { seats = x }) (fromMaybe g.seats (updateAt i seat g.seats))
  renderSetup app
  build app

-- | Change which weights the seats have chosen (from the next game on).
chooseWeights :: App -> (Array (Maybe Int) -> Array (Maybe Int)) -> Effect Unit
chooseWeights app change = do
  g <- Ref.read app.g
  choose app S.weightsChoice (\x -> _ { weights = x }) (change g.weights)

-- | Say what the chosen 連鎖縛り does (nothing when there is none), and when the neural CPUs do
-- | not use their weights.
renderNotes :: App -> Effect Unit
renderNotes app = do
  g <- Ref.read app.g
  D.setTextId Id.weightsNote (if g.think == thinkBest && elem (Cpu neuralLevel) (seatsInPlay g) then T.weightsUnused else "")
  D.setTextId Id.minChainNote
    if g.minChain <= noMinChain then ""
    else if g.players == 1 then T.ruleAlone
    else T.ruleNote g.minChain

-- | Leave a game for the setup screen.
showSetup :: App -> Effect Unit
showSetup app = do
  Ref.modify_ (_ { running = false, paused = false }) app.g
  -- after a replay the boards are those of the replayed game
  Ref.read app.watching >>= \w -> when (isJust w) do
    D.setHiddenId Id.speedBox true
    build app
  A.resume
  D.setHiddenId Id.pauseOverlay true
  placeSettings false
  showPanel SetupPanel
  renderSetup app

-- ---- the records ----

-- | The records' tab is filled when it is opened: a button for each measure, the best games
-- | by the one chosen, each with a way to watch it, and the totals.
wireRecords :: App -> Effect Unit
wireRecords app = do
  chosen <- Ref.new 0
  kinds <- D.byId Id.recordKinds
  buttons <- for (mapWithIndex Tuple Records.categories) \(Tuple i c) -> do
    button <- D.create "button" [ Tuple "type" "button" ] c.name
    D.appendTo kinds button
    pure (Tuple i button)
  let
    render = do
      i <- Ref.read chosen
      for_ buttons \(Tuple k button) -> D.setAttr button "aria-pressed" (show (k == i))
      for_ (Records.categories !! i) (renderRanking app)
  for_ buttons \(Tuple i button) -> D.onClick button (Ref.write i chosen *> render)
  D.onClickId (Id.tabButton recordsTab) render
  speeds <- D.byId Id.speedButtons
  faster <- for replaySpeeds \n -> do
    button <- D.create "button" [ Tuple "type" "button" ] (T.replaySpeed n)
    D.appendTo speeds button
    pure (Tuple n button)
  for_ faster \(Tuple n button) -> D.onClick button do
    Ref.modify_ (map (_ { speed = n })) app.watching
    for_ faster \(Tuple k other) -> D.setAttr other "aria-pressed" (show (k == n))
  for_ [ Id.start, Id.again ] \id -> D.onClickId id (D.setHiddenId Id.speedBox true)
  -- a replay starts at the plain speed
  D.onClickId Id.recordList do
    watching <- Ref.read app.watching
    for_ watching \w -> do
      D.setHiddenId Id.speedBox false
      for_ faster \(Tuple k other) -> D.setAttr other "aria-pressed" (show (k == w.speed))

renderRanking :: App -> Records.Category -> Effect Unit
renderRanking app c = do
  records <- Records.load
  list <- D.byId Id.recordList
  D.clear list
  let best = Records.ranking c records.entries
  when (null best) $ D.create "li" [] T.noRecords >>= D.appendTo list
  for_ (mapWithIndex Tuple best) \(Tuple i e) -> do
    row <- D.create "li" [] ""
    for_ [ show (i + 1), c.say (c.value e), T.match e, e.date ] \text -> D.create "span" [] text >>= D.appendTo row
    kept <- Records.hasReplay e.replay
    button <- D.create "button" [ Tuple "type" "button" ] (if kept then T.watch else T.noReplay)
    D.setDisabled button (not kept)
    D.onClick button (Records.loadReplay e.replay >>= traverse_ (watch app))
    D.appendTo row button
    D.appendTo list row
  let t = records.totals
  totals <- D.byId Id.recordTotals
  D.clear totals
  D.create "div" [] (T.totals t) >>= D.appendTo totals
  let
    counted = mapWithIndex (\i n -> { length: if i == chainCounts - 1 then T.orLonger chainCounts else show (i + 1), count: n }) t.chains
  D.create "div" [] (T.chainTotals (filter (\x -> x.count > 0) counted)) >>= D.appendTo totals

-- ---- the side panel ----

-- | The dots on the board, the speed of the game, and how the CPUs act.
wireSpeeds :: App -> G -> Effect Unit
wireSpeeds app g = do
  segment [ Tuple Id.gridOn true, Tuple Id.gridOff false ] g.grid \on -> do
    choose app S.gridChoice (\x -> _ { grid = x }) on
    -- a paused game is not drawn each frame, so show the change now
    D.nowMs >>= draw app
  sliderId Id.popSlider Id.popLabel
    { range: popRange, start: g.pop, say: inSeconds, move: choose app S.popChoice (\x -> _ { pop = x }) }
  sliderId Id.fallSlider Id.fallLabel
    { range: fallRange, start: g.drop, say: inSeconds, move: choose app S.dropChoice (\x -> _ { drop = x }) }
  sliderId Id.waitSlider Id.waitLabel
    { range: waitRange, start: g.wait, say: T.millis <<< round, move: choose app S.waitChoice (\x -> _ { wait = x }) }
  sliderId Id.alarmSlider Id.alarmLabel
    { range: alarmRange, start: toNumber g.alarm, say: T.alarmFrom <<< round, move: choose app S.alarmChoice (\x -> _ { alarm = x }) <<< round }
  segment (map (\k -> Tuple (Id.thinkButton k) k) (thinkLight .. thinkBest)) g.think \k -> do
    choose app S.thinkChoice (\x -> _ { think = x }) k
    renderNotes app
  segment [ Tuple Id.chainsOn true, Tuple Id.chainsOff false ] g.chains (choose app S.chainsChoice (\x -> _ { chains = x }))
  segment [ Tuple Id.quickOn false, Tuple Id.quickOff true ] g.quick (choose app S.quickChoice (\x -> _ { quick = x }))
  where
  inSeconds ms = T.seconds (Number.round (ms / 10.0) / 100.0)

-- | The board's pattern (or another one with each game) and the picture behind the page.
wireBackgrounds :: App -> G -> Effect Unit
wireBackgrounds app g = do
  menu Id.boardBackground
    (mapWithIndex (\i t -> { value: show i, label: t.name }) tiles <> [ { value: S.randomTile, label: T.randomBackground } ])
    (if g.randomTheme then S.randomTile else show g.theme)
    \v -> do
      case fromString v of
        Just t -> do
          Ref.modify_ (_ { theme = t, randomTheme = false }) app.g
          S.saveTheme t
        Nothing -> do
          t <- randomInt 0 (length tiles - 1)
          Ref.modify_ (_ { theme = t }) app.g
          choose app S.randomThemeChoice (\x -> _ { randomTheme = x }) true
      applyTile app
  D.bodyAttr "data-page" "on"
  setPage g.page
  menu Id.pageBackground (mapWithIndex (\i n -> { value: show i, label: n }) names) (show g.page) \v ->
    for_ (fromString v) \i -> do
      choose app S.pageChoice (\x -> _ { page = x }) i
      setPage i

-- | The music (all songs, one, or none, with each song's length) and the two volumes.
wireSound :: App -> Settings -> Effect Unit
wireSound app set = do
  menu Id.bgm
    ( [ { value: Music.bgmCode Music.AllSongs, label: T.allSongs } ]
        <> mapWithIndex (\i s -> { value: Music.bgmCode (Music.OneSong i), label: T.songChoice (i + 1) s.name (minutes s.seconds) }) Music.songTitles
        <> [ { value: Music.bgmCode Music.NoBgm, label: T.noMusic } ]
    )
    (Music.bgmCode set.bgm)
    \v -> do
      let m = Music.parseBgm v
      S.save S.bgmChoice m
      Music.setMode app.music app.notify m
  volume Id.volume S.volumeChoice set.volume A.setVolume
  volume Id.sfxVolume S.sfxVolumeChoice set.sfxVolume A.setSfxVolume
  -- moving the effects slider plays a beep, so that the level can be heard
  D.byId Id.sfxVolume >>= \el -> D.onInput el \_ -> A.beep volumeTest
  where
  volume id choice first apply = do
    el <- D.byId id
    setRange el volumeRange first
    apply first
    D.onInput el \v -> for_ (Number.fromString v) \x -> apply x *> S.save choice x
  -- as 5:07, rounded to whole seconds
  minutes sec =
    let t = round sec
    in show (t / 60) <> ":" <> (if t `mod` 60 < 10 then "0" else "") <> show (t `mod` 60)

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
    title <- S.get (S.slotNameChoice k)
    button <- D.create "button" [ Tuple "type" "button" ] title
    D.appendTo host button
    pure (Tuple k button)
  let
    press on = do
      for_ buttons \(Tuple k button) -> D.setAttr button "aria-pressed" (show (k == on))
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

-- | How long a button says that it has done its work (ms).
saidMs :: Int
saidMs = 1200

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
  helpButton knob.words >>= D.appendTo title
  -- what it is set to, and its buttons; the slider is below
  middle <- D.create "div" [ Tuple "class" "set" ] ""
  D.appendTo row title
  D.appendTo row middle
  let move x = setStyle app lv (knob.set x)
  let
    withSlider = do
      value <- D.create "b" [] ""
      el <- D.create "input" [ Tuple "type" "range", Tuple "aria-label" knob.words.name ] ""
      D.appendTo middle value
      D.appendTo row el
      pure { value, el }
  case knob.kind of
    S.Pick options -> choices options (knob.get tr) move >>= D.appendTo middle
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
          when (not on) $ D.setText value T.offName
      shown (not isOff)
      pick <- choices [ Tuple T.onName true, Tuple T.offName false ] (not isOff) \on -> do
        x <- Ref.read kept
        move (if on then x else off)
        shown on
        when on $ D.setText value (knob.say x)
      D.appendTo middle pick
  pure row

-- | A "?" that shows what something is for in a bubble beside it.
helpButton :: T.Words -> Effect D.Element
helpButton words = do
  button <- D.create "button" [ Tuple "type" "button", Tuple "class" "help", Tuple "aria-label" (T.explain words) ] T.helpMark
  D.onPoint button (showBubble button words.hint) hideBubble
  pure button

-- | The bubble is one element of the page, moved to whatever it is about: above it, or below
-- | where there is no room, and inside the window.
showBubble :: D.Element -> String -> Effect Unit
showBubble about text = do
  bubble <- D.byId Id.bubble
  D.setText bubble text
  D.setHidden bubble false
  a <- D.bounds about
  size <- D.bounds bubble
  win <- D.windowSize
  let
    middle = a.left + a.width / 2.0
    left = max bubbleGap (min (win.w - size.width - bubbleGap) (middle - size.width / 2.0))
    above = a.top - size.height - bubbleGap
    fits = above >= bubbleGap
    px n = toString n <> "px"
  D.setAttr bubble "class" (if fits then "above" else "below")
  D.setStyle bubble ("left:" <> px left <> ";top:" <> px (if fits then above else a.top + a.height + bubbleGap) <> ";--tip:" <> px (middle - left))

hideBubble :: Effect Unit
hideBubble = D.setHiddenId Id.bubble true

-- | The room between the bubble and what it is about, and at the window's edges (CSS pixels).
bubbleGap :: Number
bubbleGap = 8.0

-- | Buttons side by side, one pressed, as `segment` has them.
choices :: forall a. Eq a => Array (Tuple String a) -> a -> (a -> Effect Unit) -> Effect D.Element
choices options first act = do
  host <- D.create "span" [ Tuple "class" "pick" ] ""
  buttons <- for options \(Tuple name x) -> do
    button <- D.create "button" [ Tuple "type" "button" ] name
    D.appendTo host button
    pure (Tuple button x)
  let press v = for_ buttons \(Tuple button x) -> D.setAttr button "aria-pressed" (show (x == v))
  press first
  for_ buttons \(Tuple button x) -> D.onClick button (press x *> act x)
  pure host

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

-- | The count slider has this many steps to each power of ten, and runs to a million practice
-- | games.
stepsPerDecade :: Number
stepsPerDecade = 100.0

countRange :: Range
countRange = { lo: 0.0, hi: 600.0, step: 1.0 }

-- | The number of practice games at slider position `pos`: from 1 up, kept to two
-- | significant figures.
countAt :: Int -> Int
countAt pos =
  let
    x = pow 10.0 (toNumber pos / stepsPerDecade)
    mag = pow 10.0 (toNumber (max 0 (floor (log x * log10e + 1.0e-9) - 1)))
  in
    max 1 (round (toNumber (round (x / mag)) * mag))

-- | The slider's first position: 10^1.7, about 50 games.
defaultPos :: Int
defaultPos = 170

-- | How many CPUs play each practice game: the fewest (and first choice).
practiceSizeMin :: Int
practiceSizeMin = 2

-- | Imitation is capped at this many games, because a game takes long.
imitateGamesMax :: Int
imitateGamesMax = 400

-- | Learning on or off, how many practice games and how many CPUs play each, the buttons that
-- | start practice (self-play or imitation) and stop it, and reset.
wireTrainer :: App -> Effect Unit
wireTrainer app = do
  D.onClickId Id.nnLearn $ unlessBuiltin app do
    m <- Ref.read app.brain
    saveLearn (not m.learn)
    keep app (_ { learn = not m.learn })
  games <- Ref.new (countAt defaultPos)
  sliderId Id.nnCountSlider Id.nnCountLabel
    { range: countRange, start: toNumber defaultPos, say: T.gameCount <<< countAt <<< round, move: \x -> Ref.write (countAt (round x)) games }
  size <- Ref.new practiceSizeMin
  segment (map (\k -> Tuple (Id.nnPracticeSize k) k) (practiceSizeMin .. maxPlayers)) practiceSizeMin (_ `Ref.write` size)
  D.onClickId Id.nnTrain do
    -- the built-in weights stay as they are: practice goes to a copy of them
    m <- Ref.read app.brain
    when (m.id == builtinId) (copyBrain app)
    progress ""
    join (practice app <$> Ref.read games <*> Ref.read size)
  D.onClickId Id.nnImitate do
    progress ""
    Ref.read games >>= \n -> imitate app (min imitateGamesMax n)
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
    D.setAttr el "maxlength" (show nameMax)
    D.onChange el \v -> keep app (_ { name = if v == "" then T.newWeights else v }) *> offerWeights app
  D.onClickId Id.nnNew do
    id <- freshId
    learn <- learnSetting
    useNew app ((newBrain id (defaultName id)) { learn = learn })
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
  id <- freshId
  learn <- learnSetting
  useNew app m { id = id, name = T.copyOf m.name, learn = learn }

-- | The name of the files that keep all the weights.
backupName :: String
backupName = "purujelly-brains"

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
      for_ brains \b -> do
        id <- freshId
        learn <- learnSetting
        useNew app { id, name: if b.name == "" then defaultName id else b.name, net: b.net, games: b.games, learn }
      progress (T.loadedWeights (length brains))

-- | Hand over a file in the chosen form (`safe`: safetensors, else JSON).
download :: Ref Boolean -> String -> String -> F.Bytes -> Effect Unit
download safe name json bytes = Ref.read safe >>=
  if _ then F.downloadBytes (name <> ".safetensors") bytes else F.download (name <> ".json") json
