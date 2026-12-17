-- | Wiring: game flow, input, music and the side panel.
module Main (main) where

import Prelude

import Data.Array (filter, find, length, mapWithIndex, replicate, updateAt, zip, (!!), (..))
import Data.Array as Array
import Data.Foldable (for_, maximum)
import Data.Int (fromString, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Number as Number
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Background as BG
import Jelly.Core (Board, Pair, Phase(..), nColors)
import Jelly.Dom as D
import Jelly.Logic (Action(..), Env, Ev(..), Step, input, newBoard, resetBoard, update)
import Jelly.Music as Music
import Jelly.Players (Keys(..), Seat, assignKeys, boardLabel, controlsHelp, cpuLevel, cpuName, defaultSeat, keyAction, parseSeat, seatChoices, seatCode)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.View (BoardView, Panel(..), Sizes, banner, clearBoards, drawView, makeBoard, showPanel)
import Jelly.View as View

-- | Controller buttons held last frame, with auto-repeat timers for left/right.
type PadSt = { l :: Boolean, r :: Boolean, d :: Boolean, h :: Boolean, rr :: Boolean, rl :: Boolean, repL :: Number, repR :: Number }

type G =
  { running :: Boolean
  , paused :: Boolean
  , elapsed :: Number
  , theme :: Int
  , randomTheme :: Boolean
  , hi :: Int
  , players :: Int
  , seats :: Array Seat -- all four, even when fewer play
  , keys :: Array Keys
  , last :: Number
  , sideT :: Number
  , hold :: Maybe { act :: Action, t :: Number } -- touch button held down
  }

type App =
  { g :: Ref G
  , boards :: Ref (Array Board)
  , views :: Ref (Array BoardView)
  , sizes :: Ref Sizes
  , pairs :: Ref (Array Pair)
  , pads :: Ref (Array PadSt)
  , music :: Ref Music.MState
  , notify :: String -> Effect Unit
  }

padIdle :: PadSt
padIdle = { l: false, r: false, d: false, h: false, rr: false, rl: false, repL: 0.0, repR: 0.0 }

seatsInPlay :: G -> Array Seat
seatsInPlay g = map (\i -> fromMaybe (defaultSeat i) (g.seats !! i)) (0 .. (g.players - 1))

-- ---- boards ----

modifyBoard :: App -> Int -> (Board -> Board) -> Effect Unit
modifyBoard app i f = Ref.modify_ (map (\b -> if b.idx == i then f b else b)) app.boards

stopSoftDrop :: App -> Int -> Effect Unit
stopSoftDrop app i = modifyBoard app i (_ { soft = false })

firstHuman :: App -> Effect (Maybe Int)
firstHuman app = map _.idx <<< find (\b -> isNothing b.cpu) <$> Ref.read app.boards

envOf :: App -> Effect Env
envOf app = do
  g <- Ref.read app.g
  ps <- Ref.read app.pairs
  pure { pairs: ps, players: g.players, elapsed: g.elapsed }

-- | Every board draws from the same queue of pairs; keep it ahead of them.
ensurePairs :: App -> Effect Unit
ensurePairs app = do
  bs <- Ref.read app.boards
  ps <- Ref.read app.pairs
  let need = fromMaybe 0 (maximum (map _.qi bs)) + 4
  when (length ps < need) do
    a <- randomInt 0 (nColors - 1)
    b <- randomInt 0 (nColors - 1)
    Ref.write (Array.snoc ps { a, b }) app.pairs
    ensurePairs app

-- ---- events ----

sfx :: Ev -> Effect Unit
sfx = case _ of
  EvMove -> A.tone 330.0 0.04 "triangle" 0.04 0.0
  EvRotate -> A.tone 520.0 0.06 "sine" 0.05 1.4
  EvLock -> A.tone 180.0 0.1 "sine" 0.08 0.6
  EvChain c -> for_ (zip [ 0, 4, 7, 12 ] [ 0, 55, 110, 165 ]) \(Tuple st ms) ->
    D.after ms (A.tone (440.0 * Number.pow 2.0 (toNumber (st + c * 2) / 12.0)) 0.12 "sine" 0.07 0.0)
  EvGarbage -> A.tone 120.0 0.25 "square" 0.05 0.5
  EvLose -> A.tone 300.0 0.5 "triangle" 0.08 0.3
  EvAttack _ -> pure unit

-- | Store a board's new state and act on its events.
applyStep :: App -> Int -> Step -> Effect Unit
applyStep app i st = do
  Ref.modify_ (\bs -> fromMaybe bs (updateAt i st.b bs)) app.boards
  g <- Ref.read app.g
  for_ st.evs \ev -> do
    when (isNothing st.b.cpu || g.players == 1) (sfx ev)
    case ev of
      EvAttack n -> attack app i n
      EvLose -> do
        when (g.players > 1) $ withView app i (_ `banner` "まけ…")
        checkEnd app
      _ -> pure unit

withView :: App -> Int -> (BoardView -> Effect Unit) -> Effect Unit
withView app i f = Ref.read app.views >>= \vs -> for_ (vs !! i) f

-- | Send garbage to the current target while a chain lasts, else to a random rival.
attack :: App -> Int -> Int -> Effect Unit
attack app from n = do
  bs <- Ref.read app.boards
  for_ (bs !! from) \me -> do
    let
      rivals = filter (\b -> b.idx /= from && b.alive) bs
      kept = find (\b -> b.idx == me.target) rivals
    tgt <- case kept of
      Just t | me.chain > 1 -> pure (Just t.idx)
      _ | length rivals == 0 -> pure Nothing
      _ -> do
        k <- randomInt 0 (length rivals - 1)
        pure (map _.idx (rivals !! k))
    for_ tgt \t -> do
      modifyBoard app t (\b -> b { pending = b.pending + n })
      modifyBoard app from (_ { target = t })

doInput :: App -> Int -> Action -> Boolean -> Effect Unit
doInput app i act rep = do
  g <- Ref.read app.g
  when (g.running && not g.paused) do
    bs <- Ref.read app.boards
    for_ (bs !! i) \b -> applyStep app i (input act rep b)

-- ---- building boards ----

relayout :: App -> Effect Unit
relayout app = do
  Ref.read app.views >>= View.layout >>= flip Ref.write app.sizes
  -- resizing a canvas blanks it, so repaint now in case frames are not drawing
  Ref.read app.g >>= \g -> draw app g.last

build :: App -> Effect Unit
build app = do
  g <- Ref.read app.g
  let
    seats = seatsInPlay g
    keys = assignKeys seats
  clearBoards
  vs <- for (Array.zip (0 .. (g.players - 1)) (Array.zip seats keys)) \(Tuple i (Tuple seat k)) ->
    makeBoard (boardLabel g.players i seat k)
  bs <- for (Array.zip (0 .. (g.players - 1)) seats) \(Tuple i seat) ->
    newBoard i (cpuLevel seat) <$> randomInt 1 2000000000
  Ref.write bs app.boards
  Ref.write vs app.views
  Ref.write (replicate g.players padIdle) app.pads
  Ref.write g { keys = keys } app.g
  -- tapping the first person's board rotates their piece
  firstHuman app >>= \mi -> for_ mi \i -> for_ (vs !! i) \v -> D.onPointerDown v.cvEl do
    gg <- Ref.read app.g
    when gg.running (doInput app i ARotR false)
    pure gg.running
  D.bodyClass "multi" (g.players > 1)
  relayout app

-- ---- game flow ----

start :: App -> Effect Unit
start app = do
  A.init
  build app
  g <- Ref.read app.g
  th <- if g.randomTheme then randomInt 0 (length BG.names - 1) else pure g.theme
  Ref.write g { theme = th, running = true, paused = false, elapsed = 0.0 } app.g
  Ref.write [] app.pairs
  ensurePairs app
  env <- envOf app
  bs <- Ref.read app.boards
  for_ bs \b -> applyStep app b.idx (resetBoard env b)
  showPanel NoPanel
  D.byId "pz" >>= (_ `D.setText` "一時停止")
  Music.start app.music app.notify

checkEnd :: App -> Effect Unit
checkEnd app = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  let alive = filter _.alive bs
  when g.running $
    if g.players == 1 then
      for_ (bs !! 0) \b -> when (not b.alive) do
        let hi = if isNothing b.cpu then max g.hi b.score else g.hi
        Ref.write g { running = false, hi = hi } app.g
        S.saveHi hi
        showPanel (ResultPanel "ゲームオーバー" ("スコア " <> show b.score <> "　さいだい " <> show b.maxChain <> " 連鎖"))
    else when (length alive <= 1) do
      Ref.write g { running = false } app.g
      case alive !! 0 of
        Just w -> do
          withView app w.idx (_ `banner` "かち！")
          modifyBoard app w.idx (_ { phase = Idle, cur = Nothing })
          D.after 900 $ showPanel $ ResultPanel ("P" <> show (w.idx + 1) <> " のかち！")
            (maybe "おめでとう！" (\lv -> "CPU " <> cpuName lv <> " のかち") w.cpu)
        Nothing -> showPanel (ResultPanel "ひきわけ" "")

showSetup :: App -> Effect Unit
showSetup app = do
  Ref.modify_ (_ { running = false, paused = false }) app.g
  A.resume
  D.byId "pov" >>= (_ `D.setHidden` true)
  showPanel SetupPanel
  renderSetup app

togglePause :: App -> Effect Unit
togglePause app = do
  g <- Ref.read app.g
  when g.running do
    let p = not g.paused
    Ref.write g { paused = p } app.g
    D.byId "pz" >>= (_ `D.setText` (if p then "つづける" else "一時停止"))
    D.byId "pov" >>= (_ `D.setHidden` (not p))
    if p then A.suspend else A.resume

-- ---- setup screen and side panel ----

setPlayers :: App -> Int -> Effect Unit
setPlayers app n = do
  Ref.modify_ (_ { players = n }) app.g
  S.savePlayers n
  renderSetup app
  build app

setSeat :: App -> Int -> Seat -> Effect Unit
setSeat app i seat = do
  g <- Ref.modify (\x -> x { seats = fromMaybe x.seats (updateAt i seat x.seats) }) app.g
  S.saveSeats g.seats
  renderSetup app
  build app

renderSetup :: App -> Effect Unit
renderSetup app = do
  g <- Ref.read app.g
  let seats = seatsInPlay g
  for_ (1 .. 4) \k -> D.byId ("np" <> show k) >>= \b -> D.setAttr b "aria-pressed" (show (k == g.players))
  host <- D.byId "slots"
  D.clear host
  for_ (Array.zip (0 .. (length seats - 1)) seats) \(Tuple i seat) -> do
    lab <- D.create "label" [ Tuple "class" "slot" ] ""
    D.create "span" [] ("P" <> show (i + 1)) >>= D.appendTo lab
    sel <- D.create "select" [ Tuple "data-i" (show i) ] ""
    D.setOptions sel (map (\c -> { value: seatCode c.seat, label: c.label }) seatChoices)
    D.setValue sel (seatCode seat)
    D.onChange sel \v -> for_ (parseSeat v) (setSeat app i)
    D.appendTo lab sel
    D.appendTo host lab
  D.byId "ctl" >>= (_ `D.setText` controlsHelp seats)

updSide :: App -> Effect Unit
updSide app = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  let b0 = bs !! 0
  D.byId "mc" >>= (_ `D.setText` show (fromMaybe 0 (map _.maxChain b0)))
  D.byId "hs" >>= (_ `D.setText` show (max g.hi (if g.players == 1 then fromMaybe 0 (map _.score b0) else 0)))

-- ---- per-frame work ----

pollPads :: App -> Number -> Effect Unit
pollPads app dt = do
  g <- Ref.read app.g
  for_ (Array.zip (0 .. (length g.keys - 1)) g.keys) \(Tuple i k) -> case k of
    PadKeys n | n < 2 -> do
      p <- D.gamepad n
      when p.ok do
        ps <- Ref.read app.pads
        let
          prev = fromMaybe padIdle (ps !! i)
          press now was act = when (now && not was) (doInput app i act false)
          repeat held was r act
            | not held = pure 0.0
            | not was = pure 200.0
            | r - dt <= 0.0 = doInput app i act true $> 70.0
            | otherwise = pure (r - dt)
        press p.l prev.l ALeft
        press p.r prev.r ARight
        press p.d prev.d ADown
        press p.h prev.h AHard
        press p.rr prev.rr ARotR
        press p.rl prev.rl ARotL
        when (not p.d && prev.d) (stopSoftDrop app i)
        repL <- repeat p.l prev.l prev.repL ALeft
        repR <- repeat p.r prev.r prev.repR ARight
        let st = { l: p.l, r: p.r, d: p.d, h: p.h, rr: p.rr, rl: p.rl, repL, repR }
        Ref.modify_ (\xs -> fromMaybe xs (updateAt i st xs)) app.pads
    _ -> pure unit

-- | Repeat left/right while a touch button is held.
holdRepeat :: App -> Number -> Effect Unit
holdRepeat app dt = do
  g <- Ref.read app.g
  case g.hold of
    Just h | h.act == ALeft || h.act == ARight -> do
      let t = h.t + dt
      if t >= 70.0 then do
        Ref.write g { hold = Just h { t = 0.0 } } app.g
        firstHuman app >>= \mi -> for_ mi \i -> doInput app i h.act true
      else Ref.write g { hold = Just h { t = t } } app.g
    _ -> pure unit

frame :: App -> Number -> Effect Unit
frame app now = do
  g <- Ref.read app.g
  let dt = min 50.0 (if g.last == 0.0 then 16.0 else now - g.last)
  Ref.write g { last = now } app.g
  when (g.running && not g.paused) do
    Ref.modify_ (\x -> x { elapsed = x.elapsed + dt }) app.g
    pollPads app dt
    holdRepeat app dt
    ensurePairs app
    env <- envOf app
    n <- length <$> Ref.read app.boards
    for_ (0 .. (n - 1)) \i -> do
      cur <- Ref.read app.boards
      for_ (cur !! i) \b -> when b.alive (applyStep app i (update env dt b))
  -- finished boards keep their particles moving
  when (not g.running && not g.paused) do
    env <- envOf app
    Ref.modify_ (map (\b -> if b.alive then b else (update env dt b { phase = Dead }).b)) app.boards
  -- a paused game is hidden behind its overlay and does not change
  unless g.paused (draw app now)
  g2 <- Ref.read app.g
  let side = g2.sideT + dt
  if side > 200.0 then do
    Ref.write g2 { sideT = 0.0 } app.g
    updSide app
  else Ref.write g2 { sideT = side } app.g

draw :: App -> Number -> Effect Unit
draw app now = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  vs <- Ref.read app.views
  z <- Ref.read app.sizes
  env <- envOf app
  for_ (Array.zip vs bs) \(Tuple v b) -> drawView v z g.theme now env b

-- ---- start-up ----

mmss :: Number -> String
mmss sec = show (t / 60) <> ":" <> (if t `mod` 60 < 10 then "0" else "") <> show (t `mod` 60)
  where
  t = round sec

main :: Effect Unit
main = do
  set <- S.load
  g <- Ref.new
    { running: false, paused: false, elapsed: 0.0
    , theme: set.theme, randomTheme: set.randomTheme, hi: set.hi
    , players: set.players, seats: set.seats
    , keys: [], last: 0.0, sideT: 0.0, hold: Nothing
    }
  boards <- Ref.new []
  views <- Ref.new []
  sizes <- Ref.new { s: 1.0, h: 1.0, nxw: 1.0, nxh: 1.0 }
  pairs <- Ref.new []
  pads <- Ref.new []
  music <- Music.newMusic set.bgm
  nowEl <- D.byId "now"
  let app = { g, boards, views, sizes, pairs, pads, music, notify: D.setText nowEl }

  -- side panel: backgrounds, BGM and volume
  bgsel <- D.byId "bgsel"
  D.setOptions bgsel (mapWithIndex (\i n -> { value: show i, label: n }) BG.names <> [ { value: "rand", label: "ゲームごとにランダム" } ])
  D.setValue bgsel (if set.randomTheme then "rand" else show set.theme)
  D.onChange bgsel \v -> case fromString v of
    Just t -> do
      Ref.modify_ (_ { theme = t, randomTheme = false }) g
      S.saveTheme t
    Nothing -> do
      t <- randomInt 0 (length BG.names - 1)
      Ref.modify_ (_ { theme = t, randomTheme = true }) g
      S.saveRandomTheme
  pagebg <- D.byId "pagebg"
  D.setValue pagebg set.page
  D.bodyAttr "data-page" set.page
  D.onChange pagebg \v -> do
    D.bodyAttr "data-page" v
    S.savePage v
  bgm <- D.byId "bgm"
  D.setOptions bgm
    ( [ { value: Music.bgmCode Music.AllSongs, label: "全曲じゅんばん" } ]
        <> mapWithIndex (\i s -> { value: Music.bgmCode (Music.OneSong i), label: show (i + 1) <> ". " <> s.name <> "（" <> mmss s.seconds <> "）" }) Music.songTitles
        <> [ { value: Music.bgmCode Music.NoBgm, label: "なし" } ]
    )
  D.setValue bgm (Music.bgmCode set.bgm)
  D.onChange bgm \v -> do
    let m = Music.parseBgm v
    S.saveBgm m
    Music.setMode music app.notify m
  vol <- D.byId "vol"
  D.setValue vol (show set.volume)
  A.setVolume set.volume
  D.onInput vol \v -> for_ (Number.fromString v) \x -> do
    A.setVolume x
    S.saveVolume x

  -- setup screen and buttons
  for_ (1 .. 4) \n -> D.byId ("np" <> show n) >>= \b -> D.onClick b (setPlayers app n)
  let button id f = D.byId id >>= \el -> D.onClick el f
  button "go" (start app)
  button "again" (start app)
  button "back" (showSetup app)
  button "menu" (showSetup app)
  button "pz" (togglePause app)
  button "resume" (togglePause app)

  -- keyboard
  D.onKeyDown \code rep -> do
    gg <- Ref.read g
    if code == "KeyP" || code == "Escape" then togglePause app $> true
    else if not gg.running then do
      oh <- D.byId "ov" >>= D.isHidden
      sh <- D.byId "setup" >>= D.isHidden
      if code == "Enter" && not oh && not sh then start app $> true else pure false
    else do
      let hits = Array.catMaybes (mapWithIndex (\i k -> Tuple i <$> keyAction k code) gg.keys)
      for_ hits \(Tuple i a) -> doInput app i a rep
      pure (length hits > 0)
  D.onKeyUp \code -> do
    gg <- Ref.read g
    for_ (mapWithIndex Tuple gg.keys) \(Tuple i k) ->
      when (keyAction k code == Just ADown) (stopSoftDrop app i)

  -- touch buttons (first person)
  let
    touch id act = D.byId id >>= \el -> D.onHold el
      ( do
          firstHuman app >>= \mi -> for_ mi \i -> doInput app i act false
          Ref.modify_ (_ { hold = Just { act, t: -130.0 } }) g
      )
      ( do
          Ref.modify_ (_ { hold = Nothing }) g
          when (act == ADown) $ firstHuman app >>= \mi -> for_ mi (stopSoftDrop app)
      )
  touch "bl" ALeft
  touch "br" ARight
  touch "bd" ADown
  touch "bz" ARotL
  touch "bx" ARotR

  D.onResize (relayout app)
  Music.setMode music app.notify set.bgm
  D.every 25 (Music.tick music app.notify)
  build app
  renderSetup app
  updSide app
  D.animate (frame app)
