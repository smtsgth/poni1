-- | The controls of the page: the setup screen, the records and the settings that are not about
-- | the CPUs' cards (those are in `Jelly.CpuCards`, the keys that play the game in
-- | `Jelly.Input`). The buttons, sliders and menus are in `src/page.html`; this module finds each
-- | by its id (`Jelly.Ids`) and connects it. A choice is put into the game's state (`app.g`)
-- | and saved (`Jelly.Settings`); what depends on it shows it by itself (`App.follow`).
module Jelly.Setup (wireControls) where

import Prelude

import Data.Array (elem, filter, head, mapWithIndex, null, (!!), (..))
import Data.Foldable (for_, traverse_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (fromString, round)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App, G, draw, follow, randomTheme, seatsInPlay)
import Jelly.Backgrounds (names, setPage, tileAt)
import Jelly.Config (alarmRange, chainCounts, fallRange, maxMinChain, maxPlayers, neuralLevel, noMinChain, popRange, replaySpeeds, styleSteps, thinkBest, thinkDeep, thinkLight, volumeRange, waitRange)
import Jelly.Core (setAt)
import Jelly.CpuCards (chooseWeights, wireCpus, wireNeural, wireSeatMenus)
import Jelly.Dom as D
import Jelly.Game (build, start, togglePause, watch)
import Jelly.Ids as Id
import Jelly.Look (tiles)
import Jelly.Music as Music
import Jelly.Players (Seat(..), controlsHelp, parseChoice, playerName)
import Jelly.Records as Records
import Jelly.Share (wireShare)
import Jelly.Settings (Settings)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.SoundMix (volumeTest)
import Jelly.Text as T
import Jelly.View (Panel(..), placeSettings, recordsTab, showPanel, showTab, tabs)
import Jelly.Widgets (helpButton, hideBubble, showBubble, adjust, buttonRow, choose, menu, plainButton, segment, setRange, sliderId, wholeRange, wholeSliderId)

-- | Connect everything.
wireControls :: App -> Settings -> Effect Unit
wireControls app set = do
  g <- Ref.read app.g
  wireSetup app g
  wireGame app g
  followScores app
  wireBackgrounds app g
  wireSound app set
  wireCpus app
  wireNeural app

-- ---- the setup screen ----

-- | The number of players, 連鎖縛り, and the buttons that start a game or leave it.
wireSetup :: App -> G -> Effect Unit
wireSetup app g = do
  -- another number of players needs other boards, which are shown behind the settings at once
  segment (map (\n -> Tuple (Id.playersButton n) n) (1 .. maxPlayers)) g.players \n -> do
    choose @"players" app S.playersChoice n
    build app
  wholeSliderId Id.minChain Id.minChainLabel
    { range: wholeRange noMinChain maxMinChain
    , start: g.minChain
    , say: \n -> if n == noMinChain then T.noRule else T.ruleChoice n
    , move: choose @"minChain" app S.minChainChoice
    }
  for_ [ Id.start, Id.again ] \id -> D.onClickId id (start app)
  for_ [ Id.back, Id.menu, Id.quit ] \id -> D.onClickId id (showSetup app)
  for_ (0 .. (tabs - 1)) \k -> D.onClickId (Id.tabButton k) (showTab k)
  -- what depends on the choices is drawn again when they change
  follow app (seatsInPlay <$> Ref.read app.g) (renderSeats app)
  wireSeatMenus app
  followNotes app
  wireRecords app >>= wireShare app
  for_ [ Id.pause, Id.resume ] \id -> D.onClickId id (togglePause app)

-- | A row for each player, with the menus of the seat (`CpuCards.wireSeatMenus` fills them), and
-- | the line that says which keys they have.
renderSeats :: App -> Array Seat -> Effect Unit
renderSeats app seats = do
  host <- D.byId Id.seats
  D.clear host
  forWithIndex_ seats \i seat -> do
    row <- D.addNew host "div" [ Tuple "class" "slot" ] ""
    void $ D.addNew row "span" [] (playerName i)
    menus <- D.addNew row "div" [ Tuple "class" "seat" ] ""
    let
      select id label change = do
        el <- D.addNew menus "select" [ Tuple "id" id, Tuple "aria-label" label ] ""
        D.onChange el change
    -- (another choice needs new boards, with their labels and keys)
    select (Id.seatMenu i) (playerName i) \v -> for_ (parseChoice v) (setSeat app i)
    -- only a neural CPU has weights to choose
    when (seat == Cpu neuralLevel) $ select (Id.seatWeights i) (T.weightsFor (playerName i)) \v ->
      chooseWeights app (setAt i (fromString v)) *> build app
  D.setTextId Id.controlsLine (controlsHelp seats)

-- | Change who sits at board `i`, and by which kept set of settings an ordinary CPU plays.
setSeat :: App -> Int -> { seat :: Seat, set :: Maybe Int } -> Effect Unit
setSeat app i chosen = do
  adjust @"seats" app S.seatsChoice (setAt i chosen.seat)
  adjust @"seatSets" app S.seatSetsChoice (setAt i chosen.set)
  build app

-- | Say what the chosen 連鎖縛り does (nothing when there is none), and when the neural CPUs do
-- | not use their weights.
followNotes :: App -> Effect Unit
followNotes app = do
  follow app (weightsNote <$> Ref.read app.g) (D.setTextId Id.weightsNote)
  follow app (ruleNote <$> Ref.read app.g) (D.setTextId Id.minChainNote)
  where
  weightsNote g = if g.think >= thinkBest && elem (Cpu neuralLevel) (seatsInPlay g) then T.weightsUnused else ""
  ruleNote g
    | g.minChain <= noMinChain = ""
    | g.players == 1 = T.ruleAlone
    | otherwise = T.ruleNote g.minChain

-- | Leave a game for the setup screen, or a replay for the records it was chosen from.
showSetup :: App -> Effect Unit
showSetup app = do
  Ref.modify_ (_ { running = false, paused = false }) app.g
  replayed <- isJust <$> Ref.read app.watching
  -- after a replay the boards are those of the replayed game
  when replayed (build app)
  A.resume
  D.setHiddenId Id.pauseOverlay true
  placeSettings false
  when replayed (showTab recordsTab)
  showPanel SetupPanel

-- ---- the records ----

-- | The records' tab is filled when it is opened: whose records, a button for each measure, the
-- | best games by the one chosen, each with a way to watch it, and the totals. Gives the drawing
-- | of it, for when the records change while it is open.
wireRecords :: App -> Effect (Effect Unit)
wireRecords app = do
  -- what is shown now: whose records, and by which measure (its place in `categories`)
  whose <- Ref.new Records.People
  chosen <- Ref.new 0
  who <- D.byId Id.recordWho
  kinds <- D.byId Id.recordKinds
  let
    render = do
      w <- Ref.read whose
      i <- Ref.read chosen
      for_ (Records.categories !! i) (renderRanking app w)
  void $ buttonRow who [ Tuple T.human Records.People, Tuple T.cpus Records.Cpus ] (Just Records.People) \w -> Ref.write w whose *> render
  void $ buttonRow kinds (mapWithIndex (\i c -> Tuple c.name i) Records.categories) (Just 0) \i -> Ref.write i chosen *> render
  D.onClickId (Id.tabButton recordsTab) render
  -- clearing takes a second press, as it cannot be undone and reaches the other devices
  armed <- Ref.new false
  let
    arm on = do
      Ref.write on armed
      D.setTextId Id.recordClear (if on then T.clearSure else T.clearRecords)
  arm false
  D.onClickId (Id.tabButton recordsTab) (arm false)
  D.onClickId Id.recordClear do
    sure <- Ref.read armed
    if not sure then arm true
    else do
      D.nowMs >>= Records.clear
      choose @"hi" app S.hiChoice 0
      arm false
      render
  -- the speeds of a replay, beside the boards while one runs
  speeds <- D.byId Id.speedButtons
  pressSpeed <- buttonRow speeds (map (\n -> Tuple (T.replaySpeed n) n) replaySpeeds) Nothing \n ->
    Ref.modify_ (map (_ { speed = n })) app.watching
  -- a click in the list may have started a replay, which has a speed of its own
  D.onClickId Id.recordList (Ref.read app.watching >>= traverse_ (pressSpeed <<< _.speed))
  pure render

-- | The best games of people or of CPUs by one measure, and the totals of all their games.
renderRanking :: App -> Records.Who -> Records.Category -> Effect Unit
renderRanking app who c = do
  records <- Records.shown who
  list <- D.byId Id.recordList
  D.clear list
  D.setAttr list "class" (if who == Records.Cpus then "named" else "")
  let best = Records.ranking c records.entries
  -- an empty list says why it is empty
  when (null best) do
    let
      why
        | records.totals.games > 0 = T.noneOfKind
        | who == Records.People = T.noRecords
        | otherwise = T.noCpuRecords
    void $ D.addNew list "li" [ Tuple "class" "empty" ] why
  forWithIndex_ best \i e -> do
    row <- D.addNew list "li" [] ""
    -- (only CPUs' entries have a name; the stylesheet makes room for it by "named")
    let name = if who == Records.Cpus then [ e.name ] else []
    for_ ([ show (i + 1), c.say (c.value e) ] <> name <> [ T.match e, e.date ]) \text ->
      D.addNew row "span" [] text
    -- the replay may be gone, as only so much is kept
    kept <- Records.hasReplay e.replay
    button <- plainButton (if kept then T.watch else T.noReplay)
    D.setDisabled button (not kept)
    D.onClick button (Records.loadReplay e.replay >>= traverse_ (watch app (showSetup app)))
    D.appendTo row button
  renderTotals records.totals

-- | Below the list: what all games come to, and how many chains of each length there were.
renderTotals :: Records.Totals -> Effect Unit
renderTotals t = do
  totals <- D.byId Id.recordTotals
  D.clear totals
  let
    counted = mapWithIndex (\i n -> { length: if i == chainCounts - 1 then T.orLonger chainCounts else show (i + 1), count: n }) t.chains
    made = filter (\x -> x.count > 0) counted
    line text = void $ D.addNew totals "div" [] text
  -- nothing to add up says nothing
  when (t.games > 0) $ line (T.totals t)
  unless (null made) $ line (T.chainTotals made)

-- ---- the side panel ----

-- | The best chain and the high score of a lone player, whose game may just be beating it.
followScores :: App -> Effect Unit
followScores app = follow app look \{ chain, high } -> do
  D.setTextId Id.bestChain (show chain)
  D.setTextId Id.highScore (show high)
  where
  look = do
    g <- Ref.read app.g
    first <- head <$> Ref.read app.boards
    pure
      { chain: maybe 0 _.maxChain first
      , high: if g.players == 1 then max g.hi (maybe 0 _.score first) else g.hi
      }

-- | The settings of the game (dots and times) and those that hold for every CPU.
wireGame :: App -> G -> Effect Unit
wireGame app g = do
  segment [ Tuple Id.gridOn true, Tuple Id.gridOff false ] g.grid \on -> do
    choose @"grid" app S.gridChoice on
    -- a paused game is not drawn each frame, so show the change now
    D.nowMs >>= draw app
  -- the times, each with its label; what is moved is stored and holds from the next frame on
  sliderId Id.popSlider Id.popLabel
    { range: popRange, start: g.pop, say: inSeconds, move: choose @"pop" app S.popChoice }
  sliderId Id.fallSlider Id.fallLabel
    { range: fallRange, start: g.drop, say: inSeconds, move: choose @"drop" app S.dropChoice }
  sliderId Id.waitSlider Id.waitLabel
    { range: waitRange, start: g.wait, say: T.millis <<< round, move: choose @"wait" app S.waitChoice }
  wholeSliderId Id.alarmSlider Id.alarmLabel
    { range: alarmRange, start: g.alarm, say: T.alarmFrom, move: choose @"alarm" app S.alarmChoice }
  -- how the neural and tactics CPUs think, and what the latter play for
  wireThink app g.think
  wholeSliderId Id.styleSlider Id.styleLabel
    { range: wholeRange 0 styleSteps, start: g.style, say: T.styleName, move: choose @"style" app S.styleChoice }
  explainSlider Id.thinkTitle Id.thinkSlider T.thinkWords
  explainSlider Id.styleTitle Id.styleSlider T.styleWords
  segment [ Tuple Id.quickOn false, Tuple Id.quickOff true ] g.quick (choose @"quick" app S.quickChoice)
  where
  inSeconds ms = T.seconds (Number.round (ms / 10.0) / 100.0)

-- | Give a slider its "?" after its name; the explanation also shows while it is moved.
explainSlider :: String -> String -> T.Words -> Effect Unit
explainSlider titleId sliderId' words = do
  help <- helpButton words
  D.byId titleId >>= \title -> D.appendTo title help
  D.byId sliderId' >>= \el -> D.onHeldSlider el (showBubble help words.hint) hideBubble

-- | How the neural and tactics CPUs think: ahead over as many placements as the slider says
-- | (none at its left end), unless one of the two buttons is pressed: the teacher's way, or the
-- | search of the pairs to come. Pressing it again, or moving the slider, goes back to the
-- | slider's width.
wireThink :: App -> Int -> Effect Unit
wireThink app now = do
  kept <- if now >= thinkBest then S.get S.thinkKeptChoice else pure now
  place <- Ref.new kept
  current <- Ref.new now
  let
    press v = do
      D.setPressedId Id.thinkBestButton (v == thinkBest)
      D.setPressedId Id.thinkDeepButton (v == thinkDeep)
    set v = do
      Ref.write v current
      press v
      choose @"think" app S.thinkChoice v
    toggle v = do
      was <- Ref.read current
      at <- Ref.read place
      S.save S.thinkKeptChoice at
      set (if was == v then at else v)
  wholeSliderId Id.thinkSlider Id.thinkLabel
    { range: wholeRange thinkLight (thinkBest - 1), start: kept, say: T.thinkLooks, move: \n -> Ref.write n place *> S.save S.thinkKeptChoice n *> set n }
  press now
  D.onClickId Id.thinkBestButton (toggle thinkBest)
  D.onClickId Id.thinkDeepButton (toggle thinkDeep)

-- | The board's pattern (or another one with each game) and the picture behind the page.
wireBackgrounds :: App -> G -> Effect Unit
wireBackgrounds app g = do
  menu Id.boardBackground
    (numbered (map _.name tiles) <> [ { value: S.randomTile, label: T.randomBackground } ])
    (if g.randomTheme then S.randomTile else show g.theme)
    \v -> do
      -- a number is a pattern of its own; anything else is "another one with each game", of which
      -- one is shown right away
      case fromString v of
        Just t -> do
          Ref.modify_ (_ { theme = t, randomTheme = false }) app.g
          S.saveTheme t
        Nothing -> do
          t <- randomTheme
          Ref.modify_ (_ { theme = t }) app.g
          choose @"randomTheme" app S.randomThemeChoice true
  -- the stylesheet puts the pattern under the boards and the settings (`css/tiles.css`)
  follow app (_.theme <$> Ref.read app.g) (D.bodyAttr "data-tile" <<< tileAt)
  setPage g.page
  menu Id.pageBackground (numbered names) (show g.page) \v ->
    for_ (fromString v) \i -> do
      choose @"page" app S.pageChoice i
      setPage i

-- | The items of a menu, each standing for its place in the list.
numbered :: Array String -> Array { value :: String, label :: String }
numbered = mapWithIndex \i label -> { value: show i, label }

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
      Music.setMode app.music m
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
