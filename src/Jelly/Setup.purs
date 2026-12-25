-- | The controls of the page: the setup screen, the side panel and the neural CPU's card.
-- | (The keys that play the game are in `Jelly.Input`.) The buttons, sliders and menus are in
-- | `index.html`; this module finds each by its id (`Jelly.Ids`) and connects it. A choice is
-- | put into the game's state (`app.g`), saved (`Jelly.Settings`) and shown.
module Jelly.Setup (wireControls, renderSetup) where

import Prelude

import Data.Array (filter, head, length, mapWithIndex, updateAt, zip, (..))
import Data.Foldable (for_)
import Data.Int (floor, fromString, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (log, log10e, pow)
import Data.Number as Number
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import FFI.Files as F
import Jelly.App (App, G, applyTile, draw, seatsInPlay)
import Jelly.Backgrounds (names, setPage, tiles)
import Jelly.Brains (brainsList, builtinId, defaultName, deleteSlot, fromFile, learnSetting, nameMax, newBrain, saveLearn, slots)
import Jelly.Config (alarmMax, alarmMin, fallMsMax, maxMinChain, maxPlayers, noMinChain, popMsMax, thinkBest, thinkLight, waitMaxMs)
import Jelly.Dom as D
import Jelly.Game (build, start, togglePause)
import Jelly.Ids as Id
import Jelly.Music as Music
import Jelly.Players (Seat, controlsHelp, parseSeat, playerName, seatChoices, seatCode)
import Jelly.Practice (endPractice, freshId, imitate, keep, practice, progress, renderBrain, useBrain, useNew)
import Jelly.Settings (Settings)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.SoundMix (volumeTest)
import Jelly.Text as T
import Jelly.View (Panel(..), showPanel)

-- | Connect everything.
wireControls :: App -> Settings -> Effect Unit
wireControls app set = do
  g <- Ref.read app.g
  wireSetup app g
  wireSpeeds app g
  wireBackgrounds app g
  wireSound app set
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

-- | A slider: its id and that of the label that says (`say`) where it stands, its limits,
-- | where it stands at first, and what a move does.
type Slider =
  { id :: String, label :: String, lo :: Int, hi :: Int, start :: Number
  , say :: Number -> String, move :: Number -> Effect Unit
  }

slider :: Slider -> Effect Unit
slider s = do
  el <- D.byId s.id
  -- the value is set after the limits, or the browser would clamp it
  D.setAttr el "min" (show s.lo)
  D.setAttr el "max" (show s.hi)
  D.setValue el (show s.start)
  D.setTextId s.label (s.say s.start)
  D.onInput el \v -> for_ (Number.fromString v) \x -> s.move x *> D.setTextId s.label (s.say x)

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
      renderRule app
  for_ [ Id.start, Id.again ] \id -> D.onClickId id (start app)
  for_ [ Id.back, Id.menu ] \id -> D.onClickId id (showSetup app)
  for_ [ Id.pause, Id.resume ] \id -> D.onClickId id (togglePause app)

-- | Show a seat menu per player, the controls line, what 連鎖縛り does, and the weights in use.
renderSetup :: App -> Effect Unit
renderSetup app = do
  seats <- seatsInPlay <$> Ref.read app.g
  host <- D.byId Id.seats
  D.clear host
  for_ (zip (0 .. (length seats - 1)) seats) \(Tuple i seat) -> do
    lab <- D.create "label" [ Tuple "class" "slot" ] ""
    D.create "span" [] (playerName i) >>= D.appendTo lab
    sel <- D.create "select" [ Tuple "data-i" (show i) ] ""
    D.setOptions sel (map (\c -> { value: seatCode c.seat, label: c.label }) seatChoices)
    D.setValue sel (seatCode seat)
    D.onChange sel \v -> for_ (parseSeat v) (setSeat app i)
    D.appendTo lab sel
    D.appendTo host lab
  D.setTextId Id.controlsLine (controlsHelp seats)
  renderRule app
  renderBrain app

-- | Change who sits at board `i`.
setSeat :: App -> Int -> Seat -> Effect Unit
setSeat app i seat = do
  g <- Ref.read app.g
  choose app S.seatsChoice (\x -> _ { seats = x }) (fromMaybe g.seats (updateAt i seat g.seats))
  renderSetup app
  build app

-- | Say what the chosen 連鎖縛り does (nothing when there is none).
renderRule :: App -> Effect Unit
renderRule app = do
  g <- Ref.read app.g
  D.setTextId Id.minChainNote
    if g.minChain <= noMinChain then ""
    else if g.players == 1 then T.ruleAlone
    else T.ruleNote g.minChain

-- | Leave a game for the setup screen.
showSetup :: App -> Effect Unit
showSetup app = do
  Ref.modify_ (_ { running = false, paused = false }) app.g
  A.resume
  D.setHiddenId Id.pauseOverlay true
  showPanel SetupPanel
  renderSetup app

-- ---- the side panel ----

-- | The dots on the board, the speed of the game, and how the CPUs act.
wireSpeeds :: App -> G -> Effect Unit
wireSpeeds app g = do
  segment [ Tuple Id.gridOn true, Tuple Id.gridOff false ] g.grid \on -> do
    choose app S.gridChoice (\x -> _ { grid = x }) on
    -- a paused game is not drawn each frame, so show the change now
    D.nowMs >>= draw app
  slider
    { id: Id.popSlider, label: Id.popLabel, lo: 0, hi: round popMsMax, start: g.pop, say: inSeconds
    , move: choose app S.popChoice (\x -> _ { pop = x })
    }
  slider
    { id: Id.fallSlider, label: Id.fallLabel, lo: 0, hi: round fallMsMax, start: g.drop, say: inSeconds
    , move: choose app S.dropChoice (\x -> _ { drop = x })
    }
  slider
    { id: Id.waitSlider, label: Id.waitLabel, lo: 0, hi: round waitMaxMs, start: g.wait, say: \x -> show (round x) <> "ms"
    , move: choose app S.waitChoice (\x -> _ { wait = x })
    }
  slider
    { id: Id.alarmSlider, label: Id.alarmLabel, lo: alarmMin, hi: alarmMax, start: toNumber g.alarm, say: T.alarmFrom <<< round
    , move: choose app S.alarmChoice (\x -> _ { alarm = x }) <<< round
    }
  segment (map (\k -> Tuple (Id.thinkButton k) k) (thinkLight .. thinkBest)) g.think (choose app S.thinkChoice (\x -> _ { think = x }))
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
    D.setValue el (show first)
    apply first
    D.onInput el \v -> for_ (Number.fromString v) \x -> apply x *> S.save choice x
  -- as 5:07, rounded to whole seconds
  minutes sec =
    let t = round sec
    in show (t / 60) <> ":" <> (if t `mod` 60 < 10 then "0" else "") <> show (t `mod` 60)

-- ---- the neural CPU's card ----

-- | The count slider has this many steps to each power of ten, and runs to `countSliderMax`
-- | (a million practice games).
stepsPerDecade :: Number
stepsPerDecade = 100.0

countSliderMax :: Int
countSliderMax = 600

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
  slider
    { id: Id.nnCountSlider, label: Id.nnCountLabel, lo: 0, hi: countSliderMax, start: toNumber defaultPos, say: T.gameCount <<< countAt <<< round
    , move: \x -> Ref.write (countAt (round x)) games
    }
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
    D.onChange el \v -> keep app (_ { name = if v == "" then T.newWeights else v })
  D.onClickId Id.nnNew do
    id <- freshId
    learn <- learnSetting
    useNew app ((newBrain id (defaultName id)) { learn = learn })
  D.onClickId Id.nnCopy (copyBrain app)
  D.onClickId Id.nnDelete $ unlessBuiltin app do
    m <- Ref.read app.brain
    deleteSlot m.id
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
