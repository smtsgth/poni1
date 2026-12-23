-- | ## How the music plays
-- |
-- | Nothing is recorded: a song (`Songs.purs`) is a set of numbers and rhythm patterns, and
-- | `Compose.arrange` turns it into a list of sections (intro, themes, bridge, ending).
-- | The player here steps through it one sixteenth note at a time. `tick` (called every
-- | ~25 ms) schedules every step that falls within the next 0.2 s on the audio clock
-- | (`Sound.now`), which keeps the timing exact even if the page stutters; `playStep` then
-- | starts the drums, bass, chords, arpeggio and melody of that step.
-- | A bar has 16 steps; a section is `bars` bars; the song ends when all sections are
-- | done, and after 1.5 s the next song starts (or the same one, in one-song mode).
-- | `token` numbers each start, so that a late "instruments loaded" or "song ended"
-- | answer from an older start is ignored.
-- |
-- | Background music: five original songs composed from chord progressions and
-- | seeded motifs, arranged to run 5-7 minutes and played on sampled instruments.
-- | This module is the player; the songs and their composition live under Jelly.Music.
module Jelly.Music
  ( MState
  , Bgm(..)
  , bgmCode
  , parseBgm
  , newMusic
  , setMode
  , start
  , tick
  , songTitles
  ) where

import Prelude

import Data.Array (filter, foldl, length, take, (!!), (..))
import Data.Foldable (for_)
import Data.Int (fromString, toNumber)
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Dom (after)
import Jelly.Music.Compose (Part(..), Sec, arrange, ch, chordAt, chordSemis, fdiv, scaleOf, semi, songSeconds)
import Jelly.Music.Songs (Song, songs)
import Jelly.Sound as A

songTitles :: Array { name :: String, seconds :: Number }
songTitles = map (\s -> { name: s.name, seconds: songSeconds s }) songs

-- ---- player ----

-- | What to play: every song in turn (`AllSongs`), one song on repeat, or none. Saved as
-- | "seq", the song number, or "off".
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

-- | The player's state: the mode, the song number, whether it is sounding, the start
-- | counter, the sections of the song, where we are in it (section, bar, step) and the
-- | audio time of the next step.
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

-- | The instruments a song needs.
instsOf :: Song -> Array String
instsOf s = filter (_ /= "") [ s.lead, s.alt, s.chord, s.bass, s.arp, s.pad ]

-- | Start song `i`: load its instruments first (showing "loading"), then begin 0.1 s later
-- | and quietly load the next song's instruments in the background.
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

-- | Stop at once: a new token makes any scheduled "next song" do nothing.
stop :: Ref MState -> Effect Unit
stop ref = Ref.modify_ (\st -> st { token = st.token + 1, playing = false }) ref

-- | Change the mode while the game runs (or before: it then starts when audio is ready).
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

-- | Everything that sounds on one step `step` (0-15) of bar `bar` of a section, at time `t`
-- | (`sd` = the length of a step in seconds). Layers:
-- |   drums: hat every step marked in the pattern, kick and snare in the main parts only
-- |          (the bridge thins them out, the intro/ending have no kick/snare);
-- |   bass: from the pattern, on the chord's root (R), fifth (5), octave (8) or third (3);
-- |   chords: a chord on the steps marked in `comp`; a held pad at the start of each bar;
-- |   arpeggio: the chord notes up and down, in the second theme and later main themes;
-- |   melody: the generated tune; the bridge hands it to the second instrument.
-- | `swing` delays every other eighth a little; the very last bar rings out as one chord.
playStep :: Song -> Sec -> Int -> Int -> Number -> Number -> Effect Unit
playStep s x bar step t sd = do
  let
    key = s.key + x.tr
    deg = chordAt x.prog bar step
    cs = chordSemis s deg
    cs0 = fromMaybe 0 (cs !! 0)
    t2 = t + (if step `mod` 4 == 2 then s.swing * sd else 0.0)
    full = x.t == PartA || x.t == PartB
    brk = x.t == PartC
    edge = x.t == Intro || x.t == Outro
    lastBar = x.t == Outro && bar == 3
    at p = ch p step
    runLen p = (foldl (\a i -> if a.done then a else if ch p i == '.' then a { n = a.n + 1 } else a { done = true }) { n: 1, done: false } ((step + 1) .. 15)).n
    runLen' p = if step >= 15 then 1 else runLen p
  -- drums
  if lastBar then when (step == 0) (A.drum A.Kick t 1.0)
  else do
    when (at s.hat == 'x' && not (brk && step `mod` 4 /= 0)) $ A.drum A.Hat t2 (if step `mod` 4 /= 0 then 0.6 else 1.0)
    when (not edge && at s.kick == 'x' && not (brk && step `mod` 8 /= 0)) $ A.drum A.Kick t 1.0
    when (full && at s.snare == 'x') $ A.drum A.Snare t 1.0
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
    voices = map (\v -> let n = key + v in if n > key + 9 then n - 12 else n) (if s.seventh then cs else take 3 cs)
  when (not brk && not lastBar && at s.comp == 'x') do
    let len = min 4 (runLen' s.comp)
    for_ voices \n -> A.note s.chord n t2 (toNumber len * sd * 0.85) (if edge then 0.45 else 0.55) (-0.25)
  when (s.pad /= "" && step == 0 && (brk || full)) $ for_ voices \n -> A.note s.pad n t (16.0 * sd) 0.5 0.2
  when (lastBar && step == 0) $ for_ voices \n -> A.note (if s.pad /= "" then s.pad else s.chord) n t 2.2 0.6 0.0
  -- arpeggio
  when (step `mod` 2 == 0 && (x.t == PartB || (x.t == PartA && x.n >= 2))) do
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
        when ((x.t == PartA && x.n `mod` 3 == 2) || lastBar) $ A.note s.alt (key + 12 * s.altOct + semis) t2 dur 0.35 (-0.1)
