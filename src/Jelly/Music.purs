-- | Background music: five original songs composed from chord progressions and
-- | seeded motifs, arranged to run 5-7 minutes and played on sampled instruments.
module Jelly.Music
  ( MState
  , Bgm(..)
  , bgmCode
  , parseBgm
  , Sec
  , MNote
  , newMusic
  , setMode
  , start
  , tick
  , songTitles
  ) where

import Prelude

import Data.Array (filter, foldl, length, mapWithIndex, snoc, (!!), (..))
import Data.Int (floor, fromString, round, toNumber)
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (charAt)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Sound as A
import Jelly.Dom (after)
import Jelly.Core (nextRand)

type Song =
  { name :: String, bpm :: Number, key :: Int, minor :: Boolean, len :: Number, seed :: Int
  , swing :: Number, modu :: Int, leadOct :: Int, seventh :: Boolean
  , lead :: String, alt :: String, altOct :: Int, chord :: String, bass :: String, arp :: String, pad :: String
  , progA :: Array (Array Int), progB :: Array (Array Int), progC :: Array (Array Int)
  , bassP :: String, comp :: String, kick :: String, snare :: String, hat :: String
  , cells :: Array String, cad :: String
  }

p1 :: Array Int -> Array (Array Int)
p1 = map (\c -> [ c ])

songs :: Array Song
songs =
  [ { name: "ぷるぷるマーチ", bpm: 132.0, key: 60, minor: false, len: 330.0, seed: 11, swing: 0.0, modu: 2, leadOct: 1, seventh: false
    , lead: "marimba", alt: "glockenspiel", altOct: 2, chord: "pizzicato_strings", bass: "acoustic_bass", arp: "glockenspiel", pad: ""
    , progA: p1 [ 1, 6, 4, 5, 1, 6 ] <> [ [ 4, 5 ], [ 1 ] ], progB: p1 [ 4, 5, 3, 6, 4, 5 ] <> [ [ 2, 5 ], [ 5 ] ], progC: p1 [ 6, 4, 1, 5, 6, 4, 2, 5 ]
    , bassP: "R.......5.......", comp: "....x.......x...", kick: "x.......x.......", snare: "....x.......x..x", hat: "x.x.x.x.x.x.x.x."
    , cells: [ "x...x...x...x...", "x.x.x...x.x.x...", "x...x.x.x.......", "x.x.x.x.x...x...", "x..xx...x...x..." ], cad: "x...x...x......."
    }
  , { name: "ソーダの泡", bpm: 108.0, key: 65, minor: false, len: 360.0, seed: 23, swing: 0.33, modu: 0, leadOct: 0, seventh: true
    , lead: "flute", alt: "vibraphone", altOct: 1, chord: "electric_piano_1", bass: "acoustic_bass", arp: "vibraphone", pad: ""
    , progA: p1 [ 1, 3, 4, 5, 1, 3, 2, 5 ], progB: p1 [ 4, 4, 3, 6, 2, 2, 5, 5 ], progC: p1 [ 6, 2, 5, 1, 6, 2, 4, 5 ]
    , bassP: "R.....R.5...3...", comp: "x.....x...x.....", kick: "x.........x.....", snare: "....x.......x...", hat: "x.x.x.x.x.x.x.x."
    , cells: [ "x..x..x...x.....", "x.......x.x.x...", "..x.x...x...x...", "x...x..x....x...", "x.x...x.x......." ], cad: "x...x.x.x......."
    }
  , { name: "夜のゼリー工場", bpm: 92.0, key: 57, minor: true, len: 390.0, seed: 37, swing: 0.3, modu: 0, leadOct: 1, seventh: false
    , lead: "vibraphone", alt: "music_box", altOct: 1, chord: "electric_piano_1", bass: "acoustic_bass", arp: "music_box", pad: "string_ensemble_1"
    , progA: p1 [ 1, 6, 4, 5, 1, 6, 4, 5 ], progB: p1 [ 4, 7, 3, 6, 2, 5, 1, 5 ], progC: p1 [ 6, 7, 1, 1, 6, 7, 5, 5 ]
    , bassP: "R...3...5...8...", comp: "..x.....x.x.....", kick: "x.....x...x.....", snare: "....x.......x...", hat: "x.x.x.x.x.x.x.x."
    , cells: [ "x.....x.x...x...", "x...x...x.......", "..x...x.x.x.x...", "x.......x..x..x." ], cad: "x.......x......."
    }
  , { name: "いちごの坂道", bpm: 146.0, key: 62, minor: false, len: 335.0, seed: 41, swing: 0.0, modu: 1, leadOct: 1, seventh: false
    , lead: "steel_drums", alt: "marimba", altOct: 1, chord: "acoustic_guitar_nylon", bass: "slap_bass_1", arp: "marimba", pad: ""
    , progA: p1 [ 1, 5, 6, 3, 4, 1, 4, 5 ], progB: p1 [ 4, 5, 6, 1, 2, 4, 5, 5 ], progC: p1 [ 6, 5, 4, 5, 6, 5, 4, 5 ]
    , bassP: "R..R..R.5..5..8.", comp: "x..x..x.x..x..x.", kick: "x..x..x...x..x..", snare: "....x.......x...", hat: "xxxxxxxxxxxxxxxx"
    , cells: [ "x.x.x.x.x.x.x...", "x..x..x.x.x.x...", "x.xxx.x.x...x...", "x...x.x.x.x.x.x." ], cad: "x.x.x...x......."
    }
  , { name: "連鎖フィーバー", bpm: 164.0, key: 64, minor: true, len: 330.0, seed: 53, swing: 0.0, modu: 2, leadOct: 0, seventh: false
    , lead: "trumpet", alt: "glockenspiel", altOct: 2, chord: "pizzicato_strings", bass: "slap_bass_1", arp: "glockenspiel", pad: "string_ensemble_1"
    , progA: p1 [ 1, 7, 6, 7, 1, 7, 6, 5 ], progB: p1 [ 6, 7, 1, 1, 6, 7, 5, 5 ], progC: p1 [ 4, 5, 1, 6, 4, 5, 5, 5 ]
    , bassP: "R.R.8.R.R.R.8.R.", comp: "x.x.x.x.x.x.x.x.", kick: "x...x...x...x...", snare: "....x.......x...", hat: "x.x.x.x.x.x.x.x."
    , cells: [ "x.x.x.xxx...x...", "x..x..x.x.x.x.x.", "xxx.x.x.x...x.x.", "x.x...x.x.x.x..." ], cad: "x.x.x.x.x......."
    }
  ]

-- ---- music theory ----

scaleOf :: Boolean -> Array Int
scaleOf minor = if minor then [ 0, 2, 3, 5, 7, 8, 10 ] else [ 0, 2, 4, 5, 7, 9, 11 ]

fdiv :: Int -> Int -> Int
fdiv a b = floor (toNumber a / toNumber b)

semi :: Array Int -> Int -> Int
semi sc d = fromMaybe 0 (sc !! (d - 7 * fdiv d 7)) + 12 * fdiv d 7

chordSemis :: Song -> Int -> Array Int
chordSemis s deg =
  let
    r = deg - 1
    ds = if s.seventh then [ r, r + 2, r + 4, r + 6 ] else [ r, r + 2, r + 4 ]
    v = map (semi (scaleOf s.minor)) ds
  in
    mapWithIndex (\i n -> if s.minor && deg == 5 && i == 1 then n + 1 else n) v

chordAt :: Array (Array Int) -> Int -> Int -> Int
chordAt prog bar st =
  let
    a = fromMaybe [ 1 ] (prog !! (bar `mod` max 1 (length prog)))
    n = length a
  in
    fromMaybe 1 (a !! min (n - 1) (st * n / 16))

ch :: String -> Int -> Char
ch s i = fromMaybe '.' (charAt i s)

cellEv :: String -> Array (Tuple Int Int)
cellEv cell =
  let
    on = filter (\i -> ch cell i == 'x') (0 .. 15)
  in
    map (\k -> let s = fromMaybe 0 (on !! k) in Tuple s (min 8 (fromMaybe 16 (on !! (k + 1)) - s))) (0 .. (length on - 1))

type MNote = { len :: Int, d :: Int }

type GenSt = { seed :: Int, d :: Int, motif :: Array Int, shift :: Int, k :: Int, notes :: M.Map Int MNote }

pick :: forall a. a -> Array a -> Int -> Tuple a Int
pick dflt xs seed =
  let
    Tuple s' v = nextRand seed
  in
    Tuple (fromMaybe dflt (xs !! floor (v * toNumber (length xs)))) s'

near :: Int -> Array Int -> Int
near v ts =
  let
    cands = filter (\c -> c >= -3 && c <= 11) (foldl (\a t -> a <> map (_ + t) [ -14, -7, 0, 7, 14 ]) [] ts)
  in
    foldl (\b c -> if absI (c - v) < absI (b - v) then c else b) (fromMaybe v (cands !! 0)) cands
  where
  absI n = if n < 0 then -n else n

clampD :: Int -> Int
clampD v
  | v < -3 = -3 + (-3 - v)
  | v > 11 = 11 - (v - 11)
  | otherwise = v

-- | 8-bar melody: motif (bars 1-2), sequence (3-4), restatement (5-6), cadence (7-8).
genMelody :: Song -> Array (Array Int) -> Int -> Int -> Boolean -> M.Map Int MNote
genMelody s prog seed endDeg alt =
  let
    Tuple c0 s1 = pick "x..............." s.cells seed
    Tuple c1 s2 = pick "x..............." s.cells s1
    Tuple c6 s3 = pick "x..............." s.cells s2
    Tuple d0 s4 = pick 4 [ 2, 4, 4, 7 ] s3
    rh = [ c0, c1, c0, c1, c0, c1, c6, s.cad ]
    tones deg = [ deg - 1, deg + 1, deg + 3 ]
    doBar st0 bar =
      let
        st1 = if bar == 6 && alt then st0 { seed = seed * 7 + 99 } else st0
        st2 =
          if bar == 2 then st1 { shift = near (fromMaybe 0 (st1.motif !! 0)) (tones (chordAt prog 2 0)) - fromMaybe 0 (st1.motif !! 0), k = 0 }
          else if bar == 4 then st1 { k = 0 }
          else st1
        evs = cellEv (fromMaybe s.cad (rh !! bar))
        nEv = length evs
        doEv st (Tuple i (Tuple step len)) =
          let
            ts = tones (chordAt prog bar step)
            strong = step `mod` 4 == 0
          in
            if bar == 7 && i == nEv - 1 then
              let nd = near st.d [ endDeg ] in add st step (max len 8) nd
            else if bar < 2 || bar >= 6 then
              if strong then
                let Tuple j s' = pick 0 [ -2, -1, 0, 1, 2 ] st.seed
                    nd = near (st.d + j) ts
                in add (st { seed = s', motif = if bar < 2 then snoc st.motif nd else st.motif }) step len nd
              else
                let Tuple j s' = pick 0 [ -1, 1, -1, 1, 2, -2, 0 ] st.seed
                    nd = clampD (st.d + j)
                in add (st { seed = s', motif = if bar < 2 then snoc st.motif nd else st.motif }) step len nd
            else if bar < 4 then
              let
                base = clampD (fromMaybe 0 (st.motif !! st.k) + st.shift)
                nd = if strong then near base ts else base
              in
                add (st { k = st.k + 1 }) step len nd
            else
              add (st { k = st.k + 1 }) step len (fromMaybe st.d (st.motif !! st.k))
          where
          add stt stp ln nd = stt { d = nd, notes = M.insert (bar * 16 + stp) { len: ln, d: nd } stt.notes }
      in
        foldl doEv st2 (map (\i -> Tuple i (fromMaybe (Tuple 0 4) (evs !! i))) (0 .. (nEv - 1)))
    final = foldl doBar { seed: s4, d: d0, motif: [], shift: 0, k: 0, notes: M.empty } (0 .. 7)
  in
    final.notes

-- ---- arrangement ----

type Sec = { t :: String, bars :: Int, n :: Int, tr :: Int, prog :: Array (Array Int), mel :: M.Map Int MNote }

arrange :: Song -> Array Sec
arrange s =
  let
    barSec = 240.0 / s.bpm
    total = round (s.len / barSec)
    form = [ "A", "A", "B", "A", "C", "B", "A", "A" ]
    blank t b = { t, bars: b, n: 0, tr: 0, prog: [], mel: M.empty }
    go acc bars cnt k =
      let
        t = fromMaybe "A" (form !! (k `mod` 8))
      in
        if bars + 8 + 4 > total then acc
        else
          let
            n = fromMaybe 0 (M.lookup t cnt)
          in
            go (snoc acc (blank t 8) { n = n }) (bars + 8) (M.insert t (n + 1) cnt) (k + 1)
    body = go [ blank "I" 4 ] 4 M.empty 0
    secs = snoc body (blank "O" 4)
    withTr = (foldl (\a x -> { out: snoc a.out x { tr = if s.modu > 0 && toNumber a.pos >= toNumber total * 0.7 then s.modu else 0 }, pos: a.pos + x.bars }) { out: [], pos: 0 } secs).out
  in
    map (prepare s) withTr

prepare :: Song -> Sec -> Sec
prepare s x = case x.t of
  "I" -> x { prog = map (\i -> fromMaybe [ 1 ] (s.progA !! i)) (0 .. 3) }
  "O" -> x { prog = p1 [ 4, 5, 1, 1 ], mel = M.singleton 48 { len: 16, d: 7 } }
  t ->
    let
      prog = if t == "B" then s.progB else if t == "C" then s.progC else s.progA
      code = if t == "B" then 2 else if t == "C" then 3 else 1
    in
      x { prog = prog, mel = genMelody s prog (s.seed * 10 + code) (if t == "A" then 0 else 4) (t == "A" && x.n `mod` 2 == 1) }

songSeconds :: Song -> Number
songSeconds s = toNumber (foldl (\a x -> a + x.bars) 0 (arrange s)) * 240.0 / s.bpm

songTitles :: Array { name :: String, seconds :: Number }
songTitles = map (\s -> { name: s.name, seconds: songSeconds s }) songs

-- ---- sequencer ----

-- | Every song in turn, one song on repeat, or silence.
data Bgm = AllSongs | OneSong Int | NoBgm

derive instance eqBgm :: Eq Bgm

bgmCode :: Bgm -> String
bgmCode = case _ of
  AllSongs -> "seq"
  OneSong i -> show i
  NoBgm -> "off"

parseBgm :: String -> Bgm
parseBgm = case _ of
  "off" -> NoBgm
  v -> case fromString v of
    Just i | i >= 0 && i < length songs -> OneSong i
    _ -> AllSongs

type MState =
  { mode :: Bgm
  , idx :: Int
  , playing :: Boolean
  , token :: Int
  , secs :: Array Sec
  , si :: Int
  , bar :: Int
  , step :: Int
  , nextT :: Number
  }

newMusic :: Bgm -> Effect (Ref MState)
newMusic mode = Ref.new { mode, idx: 0, playing: false, token: 0, secs: [], si: 0, bar: 0, step: 0, nextT: 0.0 }

instsOf :: Song -> Array String
instsOf s = filter (_ /= "") [ s.lead, s.alt, s.chord, s.bass, s.arp, s.pad ]

play :: Ref MState -> (String -> Effect Unit) -> Int -> Effect Unit
play ref notify i = do
  st <- Ref.read ref
  let tok = st.token + 1
  Ref.write st { token = tok, playing = false, idx = i } ref
  rdy <- A.ready
  case songs !! i of
    Just s | rdy && st.mode /= NoBgm -> do
      notify (s.name <> "（よみこみ中）")
      A.loadInsts (instsOf s)
        ( do
            cur <- Ref.read ref
            when (cur.token == tok) do
              t <- A.now
              Ref.write cur { playing = true, secs = arrange s, si = 0, bar = 0, step = 0, nextT = t + 0.1 } ref
              notify ("♪ " <> s.name)
              case songs !! ((i + 1) `mod` length songs) of
                Just nx -> A.loadInsts (instsOf nx) (pure unit) (pure unit)
                Nothing -> pure unit
        )
        (notify "BGMを読み込めませんでした")
    _ -> pure unit

stop :: Ref MState -> Effect Unit
stop ref = Ref.modify_ (\st -> st { token = st.token + 1, playing = false }) ref

setMode :: Ref MState -> (String -> Effect Unit) -> Bgm -> Effect Unit
setMode ref notify m = do
  st <- Ref.read ref
  Ref.write st { mode = m } ref
  rdy <- A.ready
  case m of
    NoBgm -> do
      stop ref
      notify "BGM なし"
    AllSongs -> when rdy $ play ref notify (if st.playing then st.idx else 0)
    OneSong i -> when rdy $ play ref notify i

-- | Called when a game starts (after audio is unlocked).
start :: Ref MState -> (String -> Effect Unit) -> Effect Unit
start ref notify = do
  st <- Ref.read ref
  when (st.mode /= NoBgm && not st.playing) $ setMode ref notify st.mode

-- | Schedule notes slightly ahead of the audio clock. Call every ~25ms.
tick :: Ref MState -> (String -> Effect Unit) -> Effect Unit
tick ref notify = do
  st <- Ref.read ref
  when st.playing $ case songs !! st.idx of
    Nothing -> pure unit
    Just s -> do
      t <- A.now
      let sd = 60.0 / s.bpm / 4.0
      loop s sd (t + 0.2)
  where
  loop s sd horizon = do
    st <- Ref.read ref
    when (st.playing && st.nextT < horizon) do
      case st.secs !! st.si of
        Nothing -> pure unit
        Just sec -> playStep s sec st.bar st.step st.nextT sd
      let
        step' = st.step + 1
        wrapStep = step' == 16
        bar' = if wrapStep then st.bar + 1 else st.bar
        secBars = fromMaybe 4 (map _.bars (st.secs !! st.si))
        wrapBar = wrapStep && bar' >= secBars
        si' = if wrapBar then st.si + 1 else st.si
        st' = st { step = if wrapStep then 0 else step', bar = if wrapBar then 0 else bar', si = si', nextT = st.nextT + sd }
      if si' >= length st.secs then finish st'
      else do
        Ref.write st' ref
        loop s sd horizon
  finish st = do
    let tok = st.token + 1
    Ref.write st { playing = false, token = tok } ref
    when (st.mode /= NoBgm) do
      let n = if st.mode == AllSongs then (st.idx + 1) `mod` length songs else st.idx
      after 1500 do
        cur <- Ref.read ref
        when (cur.token == tok) $ play ref notify n

playStep :: Song -> Sec -> Int -> Int -> Number -> Number -> Effect Unit
playStep s x bar step t sd = do
  let
    key = s.key + x.tr
    deg = chordAt x.prog bar step
    cs = chordSemis s deg
    cs0 = fromMaybe 0 (cs !! 0)
    t2 = t + (if step `mod` 4 == 2 then s.swing * sd else 0.0)
    full = x.t == "A" || x.t == "B"
    brk = x.t == "C"
    edge = x.t == "I" || x.t == "O"
    lastBar = x.t == "O" && bar == 3
    at p = ch p step
    runLen p = (foldl (\a i -> if a.done then a else if ch p i == '.' then a { n = a.n + 1 } else a { done = true }) { n: 1, done: false } ((step + 1) .. 15)).n
    runLen' p = if step >= 15 then 1 else runLen p
  -- drums
  if lastBar then when (step == 0) (A.drum "k" t 1.0)
  else do
    when (at s.hat == 'x' && not (brk && step `mod` 4 /= 0)) $ A.drum "h" t2 (if step `mod` 4 /= 0 then 0.6 else 1.0)
    when (not edge && at s.kick == 'x' && not (brk && step `mod` 8 /= 0)) $ A.drum "k" t 1.0
    when (full && at s.snare == 'x') $ A.drum "s" t 1.0
  -- bass
  let bt = at s.bassP
  when (bt /= '.' && not (lastBar && step /= 0)) do
    let
      base = s.key - 24 + x.tr
      r = cs0 `mod` 12
      off = case bt of
        '5' -> 7
        '8' -> 12
        '3' -> fromMaybe 4 (cs !! 1) - cs0
        _ -> 0
    A.note s.bass (base + r + off) t2 (if lastBar then 2.0 else toNumber (runLen' s.bassP) * sd * 0.9) (if brk then 0.6 else 0.85) 0.0
  -- chords
  let
    voices = map (\v -> let n = key + v in if n > key + 9 then n - 12 else n) (if s.seventh then cs else filter (const true) (take3 cs))
  when (not brk && not lastBar && at s.comp == 'x') do
    let len = min 4 (runLen' s.comp)
    forEach voices \n -> A.note s.chord n t2 (toNumber len * sd * 0.85) (if edge then 0.45 else 0.55) (-0.25)
  when (s.pad /= "" && step == 0 && (brk || full)) $ forEach voices \n -> A.note s.pad n t (16.0 * sd) 0.5 0.2
  when (lastBar && step == 0) $ forEach voices \n -> A.note (if s.pad /= "" then s.pad else s.chord) n t 2.2 0.6 0.0
  -- arpeggio
  when (step `mod` 2 == 0 && (x.t == "B" || (x.t == "A" && x.n >= 2))) do
    let
      sq = [ 0, 1, 2, 1, 2, 1, 0, 1 ]
      j = fromMaybe 0 (sq !! ((step / 2) `mod` 8))
      v = fromMaybe 0 (cs !! (j `mod` max 1 (length cs)))
    A.note s.arp (key + 12 + v) t2 (sd * 1.5) 0.3 0.35
  -- melody
  case M.lookup (bar * 16 + step) x.mel of
    Nothing -> pure unit
    Just m -> do
      let
        sc = scaleOf s.minor
        lead7 = s.minor && deg == 5 && (m.d - 7 * fdiv m.d 7) == 6
        semis = semi sc m.d + (if lead7 then 1 else 0)
        dur = toNumber m.len * sd * 0.92
      if brk then A.note s.alt (key + 12 * s.altOct + semis) t2 dur 0.7 0.0
      else do
        A.note s.lead (key + 12 * s.leadOct + semis) t2 dur 0.8 0.1
        when ((x.t == "A" && x.n `mod` 3 == 2) || lastBar) $ A.note s.alt (key + 12 * s.altOct + semis) t2 dur 0.35 (-0.1)
  where
  take3 xs = map (\i -> fromMaybe 0 (xs !! i)) (0 .. (min 3 (length xs) - 1))
  forEach xs f = foldl (\acc v -> acc *> f v) (pure unit) xs
