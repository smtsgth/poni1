-- | The controls of the page: the setup screen, the records and the side panel. (The cards of
-- | the CPUs are in `Jelly.CpuCards`.)
-- | (The keys that play the game are in `Jelly.Input`.) The buttons, sliders and menus are in
-- | `src/page.html`; this module finds each by its id (`Jelly.Ids`) and connects it. A choice is
-- | put into the game's state (`app.g`), saved (`Jelly.Settings`) and shown.
module Jelly.Setup (wireControls, renderSetup) where

import Prelude

import Data.Array (elem, filter, length, mapWithIndex, null, updateAt, zip, (!!), (..))
import Data.Foldable (for_, traverse_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (fromString, round)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App, G, applyTile, draw, randomTheme, seatsInPlay)
import Jelly.Backgrounds (names, setPage)
import Jelly.Config (alarmRange, chainCounts, fallRange, maxMinChain, maxPlayers, neuralLevel, noMinChain, popRange, replaySpeeds, thinkBest, thinkLight, volumeRange, waitRange)
import Jelly.CpuCards (chooseWeights, offerSeats, wireCpus, wireNeural)
import Jelly.Dom as D
import Jelly.Game (build, start, togglePause, watch)
import Jelly.Ids as Id
import Jelly.Look (tiles)
import Jelly.Music as Music
import Jelly.Players (Seat(..), controlsHelp, parseChoice, playerName)
import Jelly.Practice (offerWeights, renderBrain)
import Jelly.Records as Records
import Jelly.Settings (Settings)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.SoundMix (volumeTest)
import Jelly.Text as T
import Jelly.View (Panel(..), matchTab, placeSettings, recordsTab, showPanel, showTab, tabs)
import Jelly.Widgets (buttonRow, choose, menu, plainButton, segment, setRange, sliderId, wholeRange, wholeSliderId)

-- | Connect everything.
wireControls :: App -> Settings -> Effect Unit
wireControls app set = do
  g <- Ref.read app.g
  wireSetup app g
  wireSpeeds app g
  wireBackgrounds app g
  wireSound app set
  wireCpus app
  wireNeural app

-- ---- the setup screen ----

-- | The number of players, 連鎖縛り, and the buttons that start a game or leave it.
wireSetup :: App -> G -> Effect Unit
wireSetup app g = do
  segment (map (\n -> Tuple (Id.playersButton n) n) (1 .. maxPlayers)) g.players \n -> do
    choose app S.playersChoice (\x -> _ { players = x }) n
    renderSetup app
    build app
  wholeSliderId Id.minChain Id.minChainLabel
    { range: wholeRange noMinChain maxMinChain
    , start: g.minChain
    , say: \n -> if n == noMinChain then T.noRule else T.ruleChoice n
    , move: \n -> choose app S.minChainChoice (\x -> _ { minChain = x }) n *> renderNotes app
    }
  for_ [ Id.start, Id.again ] \id -> D.onClickId id (start app)
  for_ [ Id.back, Id.menu, Id.quit ] \id -> D.onClickId id (showSetup app)
  for_ (0 .. (tabs - 1)) \k -> D.onClickId (Id.tabButton k) (showTab k)
  -- the weights may have learned, or been reset, since their menus were filled
  D.onClickId (Id.tabButton matchTab) (offerWeights app)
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
    -- (the menus are filled below)
    let
      select id label change = do
        el <- D.create "select" [ Tuple "id" id, Tuple "aria-label" label ] ""
        D.onChange el change
        D.appendTo menus el
    select (Id.seatMenu i) (playerName i) \v -> for_ (parseChoice v) (setSeat app i)
    when (seat == Cpu neuralLevel) $ select (Id.seatWeights i) (T.weightsFor (playerName i)) \v ->
      chooseWeights app (mapWithIndex \k w -> if k == i then fromString v else w) *> build app
    D.appendTo host row
  D.setTextId Id.controlsLine (controlsHelp seats)
  renderNotes app
  renderBrain app
  offerWeights app
  offerSeats app

-- | Change who sits at board `i`, and by which kept set of settings an ordinary CPU plays.
setSeat :: App -> Int -> { seat :: Seat, set :: Maybe Int } -> Effect Unit
setSeat app i chosen = do
  g <- Ref.read app.g
  choose app S.seatsChoice (\x -> _ { seats = x }) (fromMaybe g.seats (updateAt i chosen.seat g.seats))
  choose app S.seatSetsChoice (\x -> _ { seatSets = x }) (fromMaybe g.seatSets (updateAt i chosen.set g.seatSets))
  renderSetup app
  build app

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
  renderSetup app

-- ---- the records ----

-- | The records' tab is filled when it is opened: whose records, a button for each measure, the
-- | best games by the one chosen, each with a way to watch it, and the totals.
wireRecords :: App -> Effect Unit
wireRecords app = do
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
  speeds <- D.byId Id.speedButtons
  pressSpeed <- buttonRow speeds (map (\n -> Tuple (T.replaySpeed n) n) replaySpeeds) Nothing \n ->
    Ref.modify_ (map (_ { speed = n })) app.watching
  -- a click in the list may have started a replay, which has a speed of its own
  D.onClickId Id.recordList (Ref.read app.watching >>= traverse_ (pressSpeed <<< _.speed))

-- | The best games of people or of CPUs by one measure, and the totals of all their games.
renderRanking :: App -> Records.Who -> Records.Category -> Effect Unit
renderRanking app who c = do
  records <- Records.load who
  list <- D.byId Id.recordList
  D.clear list
  D.setAttr list "class" (if who == Records.Cpus then "named" else "")
  let best = Records.ranking c records.entries
  when (null best) do
    let
      why
        | records.totals.games > 0 = T.noneOfKind
        | who == Records.People = T.noRecords
        | otherwise = T.noCpuRecords
    D.create "li" [ Tuple "class" "empty" ] why >>= D.appendTo list
  forWithIndex_ best \i e -> do
    row <- D.create "li" [] ""
    let name = if who == Records.Cpus then [ e.name ] else []
    for_ ([ show (i + 1), c.say (c.value e) ] <> name <> [ T.match e, e.date ]) \text ->
      D.create "span" [] text >>= D.appendTo row
    kept <- Records.hasReplay e.replay
    button <- plainButton (if kept then T.watch else T.noReplay)
    D.setDisabled button (not kept)
    D.onClick button (Records.loadReplay e.replay >>= traverse_ (watch app (showSetup app)))
    D.appendTo row button
    D.appendTo list row
  renderTotals records.totals

-- | Below the list: what all games come to, and how many chains of each length there were.
renderTotals :: Records.Totals -> Effect Unit
renderTotals t = do
  totals <- D.byId Id.recordTotals
  D.clear totals
  let
    counted = mapWithIndex (\i n -> { length: if i == chainCounts - 1 then T.orLonger chainCounts else show (i + 1), count: n }) t.chains
    made = filter (\x -> x.count > 0) counted
    line text = D.create "div" [] text >>= D.appendTo totals
  -- nothing to add up says nothing
  when (t.games > 0) $ line (T.totals t)
  unless (null made) $ line (T.chainTotals made)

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
  wholeSliderId Id.alarmSlider Id.alarmLabel
    { range: alarmRange, start: g.alarm, say: T.alarmFrom, move: choose app S.alarmChoice (\x -> _ { alarm = x }) }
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
          t <- randomTheme
          Ref.modify_ (_ { theme = t }) app.g
          choose app S.randomThemeChoice (\x -> _ { randomTheme = x }) true
      applyTile app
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
