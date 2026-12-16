-- | Wiring: boards, input, layout, game flow, music and the side panel.
module Main (main) where

import Prelude

import Data.Array (all, filter, find, length, mapWithIndex, replicate, updateAt, zip, (!!), (..))
import Data.Array as Array
import Data.Foldable (for_, maximum)
import Data.Int (floor, fromString, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Sound as A
import Jelly.Gfx (getContext, setSize)
import Jelly.Dom as D
import Jelly.Background as BG
import Jelly.Core (Board, Pair, Phase(..), nColors)
import Jelly.Logic (Action(..), Env, Ev(..), Step, input, newBoard, resetBoard, update)
import Jelly.Music as Music
import Jelly.Render (drawBoard, drawNext)

type Slot = { s :: Number, h :: Number, nxw :: Number, nxh :: Number }

type PadSt = { l :: Boolean, r :: Boolean, d :: Boolean, h :: Boolean, rr :: Boolean, rl :: Boolean, repL :: Number, repR :: Number }

type G =
  { running :: Boolean
  , paused :: Boolean
  , elapsed :: Number
  , theme :: Int
  , bgRand :: Boolean
  , hi :: Int
  , n :: Int
  , slots :: Array String
  , keymaps :: Array String
  , last :: Number
  , sideT :: Number
  , hold :: Maybe { act :: Action, t :: Number }
  }

type App =
  { g :: Ref G
  , boards :: Ref (Array Board)
  , views :: Ref (Array D.BoardView)
  , sizes :: Ref (Array Slot)
  , pairs :: Ref (Array Pair)
  , pads :: Ref (Array PadSt)
  , garShown :: Ref (Array Int)
  , music :: Ref Music.MState
  }

padIdle :: PadSt
padIdle = { l: false, r: false, d: false, h: false, rr: false, rl: false, repL: 0.0, repR: 0.0 }

cpuName :: Int -> String
cpuName lv = case lv of
  0 -> "よわい"
  1 -> "ふつう"
  _ -> "つよい"

cpuOf :: String -> Int
cpuOf s = case s of
  "c0" -> 0
  "c1" -> 1
  "c2" -> 2
  _ -> -1

keyAction :: String -> String -> Maybe Action
keyAction m code =
  let
    left = case code of
      "KeyA" -> Just ALeft
      "KeyD" -> Just ARight
      "KeyS" -> Just ADown
      "KeyW" -> Just ARotR
      "KeyQ" -> Just ARotL
      "Space" -> Just AHard
      _ -> Nothing
    right = case code of
      "ArrowLeft" -> Just ALeft
      "ArrowRight" -> Just ARight
      "ArrowDown" -> Just ADown
      "ArrowUp" -> Just ARotR
      "Period" -> Just ARotL
      "Slash" -> Just ARotL
      "Enter" -> Just AHard
      "NumpadEnter" -> Just AHard
      _ -> Nothing
    extra = case code of
      "KeyZ" -> Just ARotL
      "KeyX" -> Just ARotR
      _ -> Nothing
  in
    case m of
      "all" -> case left of
        Just a -> Just a
        Nothing -> case right of
          Just a -> Just a
          Nothing -> extra
      "L" -> left
      "R" -> right
      _ -> Nothing

isDown :: Action -> Boolean
isDown a = case a of
  ADown -> true
  _ -> false

-- ---- environment ----

envOf :: App -> Effect Env
envOf app = do
  g <- Ref.read app.g
  ps <- Ref.read app.pairs
  pure { pairs: ps, players: g.n, elapsed: g.elapsed }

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

-- ---- sound for events ----

sfx :: Ev -> Effect Unit
sfx ev = case ev of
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
    when (st.b.cpu < 0 || g.n == 1) (sfx ev)
    case ev of
      EvAttack n -> attack app i n
      EvLose -> do
        vs <- Ref.read app.views
        for_ (vs !! i) \v -> when (g.n > 1) do
          D.setText v.ov "まけ…"
          D.setHidden v.ov false
        checkEnd app
      _ -> pure unit

attack :: App -> Int -> Int -> Effect Unit
attack app from n = do
  bs <- Ref.read app.boards
  case bs !! from of
    Nothing -> pure unit
    Just me -> do
      let
        opp = filter (\b -> b.idx /= from && b.alive) bs
        cur = find (\b -> b.idx == me.target && b.alive) opp
      tgt <- case cur of
        Just t | me.chain > 1 -> pure (Just t.idx)
        _ ->
          if length opp == 0 then pure Nothing
          else do
            k <- randomInt 0 (length opp - 1)
            pure (map _.idx (opp !! k))
      for_ tgt \t -> Ref.modify_
        ( \xs -> mapWithIndex
            ( \j b ->
                if j == t then b { pending = b.pending + n }
                else if j == from then b { target = t }
                else b
            )
            xs
        )
        app.boards

-- ---- layout ----

layout :: App -> Effect Unit
layout app = do
  vs <- Ref.read app.views
  win <- D.windowSize
  let
    n = max 1 (length vs)
    narrow = win.w < 760.0
    cols = if narrow && n > 2 then 2 else n
    rows = (n + cols - 1) / cols
    sideW = if narrow then 0.0 else 190.0
    availW = min (win.w - 32.0) 1500.0 - sideW - 28.0
    perW = (availW - toNumber (cols - 1) * 12.0) / toNumber cols
    reserve = if narrow then (if n > 1 then 150.0 else 300.0) else (if n > 1 then 170.0 else 230.0)
    capH = (win.h - reserve) / toNumber rows - (if n > 1 then 54.0 else 44.0)
    h0 = min capH ((perW - 8.0) / 0.72)
    h = max 150.0 (toNumber (floor (h0 / 12.0) * 12))
    s = toNumber (round (h * win.dpr / 12.0))
    nxw = toNumber (round (h * 0.2 * win.dpr))
    nxh = toNumber (round (h * 0.54 * win.dpr))
  host <- D.byId "boards"
  D.setStyle host ("grid-template-columns:repeat(" <> show cols <> ",auto)")
  for_ vs \v -> do
    D.setStyle v.cvEl (px "width" (h / 2.0) <> px "height" h)
    D.setStyle v.nxEl (px "width" (toNumber (round (h * 0.2))) <> px "height" (toNumber (round (h * 0.54))))
    setSize v.cv (round (6.0 * s)) (round (12.0 * s))
    setSize v.nx (round nxw) (round nxh)
    D.setStyle v.root (px "width" (h / 2.0 + h * 0.2 + 8.0))
  Ref.write (replicate n { s, h, nxw, nxh }) app.sizes

px :: String -> Number -> String
px k v = k <> ":" <> show v <> "px;"

-- ---- building boards ----

build :: App -> Effect Unit
build app = do
  g <- Ref.read app.g
  host <- D.byId "boards"
  D.clear host
  vs <- Array.foldM (\acc _ -> map (Array.snoc acc) (D.makeBoard host)) [] (0 .. (g.n - 1))
  let
    slotOf i = fromMaybe (if i == 0 then "h" else "c1") (g.slots !! i)
    cpus = map (\i -> cpuOf (slotOf i)) (0 .. (g.n - 1))
    humans = filter (\i -> fromMaybe 0 (cpus !! i) < 0) (0 .. (g.n - 1))
    keymapOf i =
      case Array.elemIndex i humans of
        Nothing -> "none"
        Just k ->
          if length humans == 1 then "all"
          else if k == 0 then "L"
          else if k == 1 then "R"
          else "pad" <> show (k - 2)
    keymaps = map keymapOf (0 .. (g.n - 1))
  seeds <- Array.foldM (\acc _ -> map (Array.snoc acc) (randomInt 1 2000000000)) [] (0 .. (g.n - 1))
  let bs = map (\i -> newBoard i (fromMaybe (-1) (cpus !! i)) (fromMaybe 1 (seeds !! i))) (0 .. (g.n - 1))
  Ref.write bs app.boards
  Ref.write vs app.views
  Ref.write (replicate g.n padIdle) app.pads
  Ref.write (replicate g.n (-1)) app.garShown
  Ref.write g { keymaps = keymaps } app.g
  for_ (zip (0 .. (g.n - 1)) vs) \(Tuple i v) -> do
    let
      cpu = fromMaybe (-1) (cpus !! i)
      km = fromMaybe "none" (keymaps !! i)
      lab
        | g.n == 1 && cpu < 0 = "スコア"
        | g.n == 1 = "CPU " <> cpuName cpu
        | cpu >= 0 = "P" <> show (i + 1) <> " CPU " <> cpuName cpu
        | km == "L" = "P" <> show (i + 1) <> "（WASD）"
        | km == "R" = "P" <> show (i + 1) <> "（矢印）"
        | km == "all" = "P" <> show (i + 1)
        | otherwise = "P" <> show (i + 1) <> "（パッド" <> show (i - 1) <> "）"
    D.setText v.nm lab
    when (i == fromMaybe (-1) (humans !! 0)) $ D.onPointerDown v.cvEl do
      gg <- Ref.read app.g
      if gg.running then do
        doInput app i ARotR false
        pure true
      else pure false
  D.bodyClass "multi" (g.n > 1)
  layout app

doInput :: App -> Int -> Action -> Boolean -> Effect Unit
doInput app i act rep = do
  g <- Ref.read app.g
  when (g.running && not g.paused) do
    bs <- Ref.read app.boards
    for_ (bs !! i) \b -> applyStep app i (input act rep b)

-- ---- game flow ----

start :: App -> Effect Unit
start app = do
  A.init
  build app
  g <- Ref.read app.g
  th <- if g.bgRand then randomInt 0 (length BG.names - 1) else pure g.theme
  Ref.write g { theme = th, running = true, paused = false, elapsed = 0.0 } app.g
  Ref.write [] app.pairs
  ensurePairs app
  env <- envOf app
  bs <- Ref.read app.boards
  for_ (0 .. (length bs - 1)) \i -> for_ (bs !! i) \b -> applyStep app i (resetBoard env b)
  ov <- D.byId "ov"
  D.setHidden ov true
  pz <- D.byId "pz"
  D.setText pz "一時停止"
  notify <- notifier
  Music.start app.music notify

notifier :: Effect (String -> Effect Unit)
notifier = do
  now <- D.byId "now"
  pure (D.setText now)

checkEnd :: App -> Effect Unit
checkEnd app = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  let alive = filter _.alive bs
  when g.running $
    if g.n == 1 then
      when (length alive == 0) do
        let b = fromMaybe (newBoard 0 (-1) 1) (bs !! 0)
        let hi = if b.cpu < 0 then max g.hi b.score else g.hi
        Ref.write g { running = false, hi = hi } app.g
        D.storeSet "jelly-hi" (show hi)
        showResult "ゲームオーバー" ("スコア " <> show b.score <> "　さいだい " <> show b.maxChain <> " 連鎖")
    else when (length alive <= 1) do
      Ref.write g { running = false } app.g
      case alive !! 0 of
        Just w -> do
          vs <- Ref.read app.views
          for_ (vs !! w.idx) \v -> do
            D.setText v.ov "かち！"
            D.setHidden v.ov false
          Ref.modify_ (map (\b -> if b.idx == w.idx then b { phase = Idle, cur = Nothing } else b)) app.boards
          D.after 900 $ showResult ("P" <> show (w.idx + 1) <> " のかち！") (if w.cpu < 0 then "おめでとう！" else "CPU " <> cpuName w.cpu <> " のかち")
        Nothing -> showResult "ひきわけ" ""

showResult :: String -> String -> Effect Unit
showResult t p = do
  setup <- D.byId "setup"
  res <- D.byId "result"
  rt <- D.byId "rt"
  rp <- D.byId "rp"
  ov <- D.byId "ov"
  D.setHidden setup true
  D.setHidden res false
  D.setText rt t
  D.setText rp p
  D.setHidden ov false

showSetup :: App -> Effect Unit
showSetup app = do
  Ref.modify_ (_ { running = false, paused = false }) app.g
  A.resume
  pov <- D.byId "pov"
  D.setHidden pov true
  res <- D.byId "result"
  setup <- D.byId "setup"
  ov <- D.byId "ov"
  D.setHidden res true
  D.setHidden setup false
  D.setHidden ov false
  renderSetup app

togglePause :: App -> Effect Unit
togglePause app = do
  g <- Ref.read app.g
  when g.running do
    let p = not g.paused
    Ref.write g { paused = p } app.g
    pz <- D.byId "pz"
    D.setText pz (if p then "つづける" else "一時停止")
    pov <- D.byId "pov"
    D.setHidden pov (not p)
    if p then A.suspend else A.resume

renderSetup :: App -> Effect Unit
renderSetup app = do
  g <- Ref.read app.g
  for_ (1 .. 4) \k -> do
    b <- D.byId ("np" <> show k)
    D.setAttr b "aria-pressed" (if k == g.n then "true" else "false")
  host <- D.byId "slots"
  D.clear host
  for_ (0 .. (g.n - 1)) \i -> do
    lab <- D.create "label" [ Tuple "class" "slot" ] ""
    D.create "span" [] ("P" <> show (i + 1)) >>= D.appendTo lab
    sel <- D.create "select" [ Tuple "data-i" (show i) ] ""
    D.setOptions sel
      [ { value: "h", label: "にんげん" }
      , { value: "c0", label: "CPU よわい" }
      , { value: "c1", label: "CPU ふつう" }
      , { value: "c2", label: "CPU つよい" }
      ]
    D.appendTo lab sel
    D.appendTo host lab
    D.setValue sel (fromMaybe (if i == 0 then "h" else "c1") (g.slots !! i))
    D.onChange sel \v -> do
      Ref.modify_ (\x -> x { slots = fromMaybe x.slots (updateAt i v x.slots) }) app.g
      gg <- Ref.read app.g
      D.storeSet "jelly-slots2" (joinWith "," gg.slots)
      renderSetup app
      build app
  let
    humans = filter (\i -> fromMaybe (if i == 0 then "h" else "c1") (g.slots !! i) == "h") (0 .. (g.n - 1))
    desc k p = "P" <> show (p + 1) <> "：" <> case k of
      0 -> "A D 移動・S はやく・W Q 回転・スペース 一気"
      1 -> "←→ 移動・↓ はやく・↑ . 回転・Enter 一気"
      _ -> "ゲームパッド" <> show (k - 1)
  ctl <- D.byId "ctl"
  D.setText ctl $
    if length humans == 0 then "全員CPU：対戦を見て楽しめます"
    else if length humans == 1 then "操作：←→ 移動 ／ ↓ はやく ／ ↑・X 右回転 ／ Z 左回転 ／ スペース 一気に落とす"
    else joinWith "　" (mapWithIndex desc humans)

updSide :: App -> Effect Unit
updSide app = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  mc <- D.byId "mc"
  hs <- D.byId "hs"
  let b0 = bs !! 0
  D.setText mc (show (fromMaybe 0 (map _.maxChain b0)))
  D.setText hs (show (max g.hi (if g.n == 1 then fromMaybe 0 (map _.score b0) else 0)))

-- ---- per-frame work ----

pollPads :: App -> Number -> Effect Unit
pollPads app dt = do
  g <- Ref.read app.g
  for_ (0 .. (length g.keymaps - 1)) \i -> do
    let km = fromMaybe "none" (g.keymaps !! i)
    when (km == "pad0" || km == "pad1") do
      p <- D.gamepad (if km == "pad0" then 0 else 1)
      when p.ok do
        ps <- Ref.read app.pads
        let prev = fromMaybe padIdle (ps !! i)
        let edge now was act = when (now && not was) (doInput app i act false)
        edge p.l prev.l ALeft
        edge p.r prev.r ARight
        edge p.d prev.d ADown
        edge p.h prev.h AHard
        edge p.rr prev.rr ARotR
        edge p.rl prev.rl ARotL
        when (not p.d && prev.d) $ Ref.modify_ (map (\b -> if b.idx == i then b { soft = false } else b)) app.boards
        let
          rep held was r act =
            if not held then pure 0.0
            else if not was then pure 200.0
            else do
              let r' = r - dt
              if r' <= 0.0 then doInput app i act true *> pure 70.0 else pure r'
        repL <- rep p.l prev.l prev.repL ALeft
        repR <- rep p.r prev.r prev.repR ARight
        Ref.modify_ (\xs -> fromMaybe xs (updateAt i { l: p.l, r: p.r, d: p.d, h: p.h, rr: p.rr, rl: p.rl, repL, repR } xs)) app.pads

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
    bs <- Ref.read app.boards
    for_ (0 .. (length bs - 1)) \i -> do
      cur <- Ref.read app.boards
      for_ (cur !! i) \b -> when b.alive (applyStep app i (update env dt b))
  -- finished boards keep their particles moving
  when (not g.running && not g.paused) do
    env <- envOf app
    Ref.modify_ (map (\b -> if b.alive then b else (update env dt b { phase = Dead }).b)) app.boards
  draw app now
  g2 <- Ref.read app.g
  let side = g2.sideT + dt
  if side > 200.0 then do
    Ref.write g2 { sideT = 0.0 } app.g
    updSide app
  else Ref.write g2 { sideT = side } app.g

holdRepeat :: App -> Number -> Effect Unit
holdRepeat app dt = do
  g <- Ref.read app.g
  case g.hold of
    Just h | isRep h.act -> do
      let t = h.t + dt
      if t >= 70.0 then do
        Ref.write g { hold = Just h { t = 0.0 } } app.g
        firstHuman app >>= \mi -> for_ mi \i -> doInput app i h.act true
      else Ref.write g { hold = Just h { t = t } } app.g
    _ -> pure unit
  where
  isRep a = case a of
    ALeft -> true
    ARight -> true
    _ -> false

firstHuman :: App -> Effect (Maybe Int)
firstHuman app = do
  bs <- Ref.read app.boards
  pure (map _.idx (find (\b -> b.cpu < 0) bs))

draw :: App -> Number -> Effect Unit
draw app now = do
  g <- Ref.read app.g
  bs <- Ref.read app.boards
  vs <- Ref.read app.views
  sz <- Ref.read app.sizes
  env <- envOf app
  shown <- Ref.read app.garShown
  for_ (0 .. (length bs - 1)) \i -> case bs !! i, vs !! i, sz !! i of
    Just b, Just v, Just z -> do
      ctx <- getContext v.cv
      drawBoard ctx z.s g.theme now env b
      nctx <- getContext v.nx
      drawNext nctx z.nxw z.nxh now env b
      D.setText v.sc (show b.score)
      when (fromMaybe (-1) (shown !! i) /= b.pending) do
        let
          p = b.pending
          big = min 6 (p / 30)
          mid = (p `mod` 30) / 6
          sm = p `mod` 6
          icons = replicate big "g30" <> replicate mid "g6" <> replicate sm "g1"
        D.clear v.gar
        for_ icons \c -> D.create "i" [ Tuple "class" c ] "" >>= D.appendTo v.gar
        Ref.modify_ (\xs -> fromMaybe xs (updateAt i p xs)) app.garShown
    _, _, _ -> pure unit

-- ---- setup ----

main :: Effect Unit
main = do
  hiS <- D.storeGet "jelly-hi" "0"
  themeS <- D.storeGet "jelly-bg" "0"
  bgModeS <- D.storeGet "jelly-bgmode" "fixed"
  nS <- D.storeGet "jelly-n" "1"
  slotsS <- D.storeGet "jelly-slots2" "h,c1,c1,c1"
  bgmS <- D.storeGet "jelly-bgm" "seq"
  volS <- D.storeGet "jelly-vol" "0.6"
  g <- Ref.new
    { running: false, paused: false, elapsed: 0.0
    , theme: fromMaybe 0 (fromString themeS), bgRand: bgModeS == "rand"
    , hi: fromMaybe 0 (fromString hiS)
    , n: max 1 (min 4 (fromMaybe 1 (fromString nS)))
    , slots: let xs = Array.fromFoldable (splitComma slotsS) in if length xs == 4 && all (_ /= "") xs then xs else [ "h", "c1", "c1", "c1" ]
    , keymaps: [], last: 0.0, sideT: 0.0, hold: Nothing
    }
  boards <- Ref.new []
  views <- Ref.new []
  sizes <- Ref.new []
  pairs <- Ref.new []
  pads <- Ref.new []
  garShown <- Ref.new []
  music <- Music.newMusic bgmS
  let app = { g, boards, views, sizes, pairs, pads, garShown, music }
  notify <- notifier

  -- side panel: background, BGM and volume
  bgsel <- D.byId "bgsel"
  D.setOptions bgsel (mapWithIndex (\i n -> { value: show i, label: n }) BG.names <> [ { value: "rand", label: "ゲームごとにランダム" } ])
  g0 <- Ref.read g
  D.setValue bgsel (if g0.bgRand then "rand" else show g0.theme)
  D.onChange bgsel \v -> case fromString v of
    Just t -> do
      Ref.modify_ (_ { theme = t, bgRand = false }) g
      D.storeSet "jelly-bg" v
      D.storeSet "jelly-bgmode" "fixed"
    Nothing -> do
      t <- randomInt 0 (length BG.names - 1)
      Ref.modify_ (_ { theme = t, bgRand = true }) g
      D.storeSet "jelly-bgmode" "rand"
  pageS <- D.storeGet "jelly-page" "lemon"
  pagebg <- D.byId "pagebg"
  D.setValue pagebg pageS
  D.bodyAttr "data-page" pageS
  D.onChange pagebg \v -> do
    D.bodyAttr "data-page" v
    D.storeSet "jelly-page" v
  bgm <- D.byId "bgm"
  D.setOptions bgm
    ( [ { value: "seq", label: "全曲じゅんばん" } ]
        <> mapWithIndex (\i s -> { value: show i, label: show (i + 1) <> ". " <> s.name <> "（" <> mmss s.seconds <> "）" }) Music.songTitles
        <> [ { value: "off", label: "なし" } ]
    )
  D.setValue bgm bgmS
  D.onChange bgm \v -> do
    D.storeSet "jelly-bgm" v
    Music.setMode music notify v
  vol <- D.byId "vol"
  D.setValue vol volS
  A.setVolume (fromMaybe 0.6 (Number.fromString volS))
  D.onInput vol \v -> do
    A.setVolume (fromMaybe 0.6 (Number.fromString v))
    D.storeSet "jelly-vol" v

  -- setup screen
  for_ (1 .. 4) \n -> D.byId ("np" <> show n) >>= \b -> D.onClick b do
    Ref.modify_ (_ { n = n }) g
    D.storeSet "jelly-n" (show n)
    renderSetup app
    build app
  for_ [ "go", "again" ] \id -> D.byId id >>= \el -> D.onClick el (start app)
  D.byId "back" >>= \el -> D.onClick el (showSetup app)
  D.byId "menu" >>= \el -> D.onClick el (showSetup app)
  D.byId "pz" >>= \el -> D.onClick el (togglePause app)
  D.byId "resume" >>= \el -> D.onClick el (togglePause app)

  -- keyboard
  D.onKeyDown \code rep -> do
    gg <- Ref.read g
    if code == "KeyP" || code == "Escape" then togglePause app *> pure true
    else if not gg.running then do
      ov <- D.byId "ov"
      setup <- D.byId "setup"
      oh <- D.isHidden ov
      sh <- D.isHidden setup
      if code == "Enter" && not oh && not sh then start app *> pure true else pure false
    else do
      let hits = filter (\(Tuple _ a) -> isJust a) (mapWithIndex (\i m -> Tuple i (keyAction m code)) gg.keymaps)
      for_ hits \(Tuple i ma) -> for_ ma \a -> doInput app i a rep
      pure (length hits > 0)
  D.onKeyUp \code -> do
    gg <- Ref.read g
    for_ (0 .. (length gg.keymaps - 1)) \i -> case keyAction (fromMaybe "none" (gg.keymaps !! i)) code of
      Just a | isDown a -> Ref.modify_ (map (\b -> if b.idx == i then b { soft = false } else b)) boards
      _ -> pure unit

  -- touch buttons (first human player)
  let
    touch id act = do
      el <- D.byId id
      D.onHold el
        ( do
            mi <- firstHuman app
            for_ mi \i -> doInput app i act false
            Ref.modify_ (_ { hold = Just { act, t: -130.0 } }) g
        )
        ( do
            Ref.modify_ (_ { hold = Nothing }) g
            when (isDown act) do
              mi <- firstHuman app
              for_ mi \i -> Ref.modify_ (map (\b -> if b.idx == i then b { soft = false } else b)) boards
        )
  touch "bl" ALeft
  touch "br" ARight
  touch "bd" ADown
  touch "bz" ARotL
  touch "bx" ARotR

  D.onResize (layout app)
  Music.setMode music notify bgmS
  D.every 25 (Music.tick music notify)
  build app
  renderSetup app
  updSide app
  D.animate (frame app)
  where
  mmss sec = let t = round sec in show (t / 60) <> ":" <> (if t `mod` 60 < 10 then "0" else "") <> show (t `mod` 60)
  splitComma s = split (Pattern ",") s

