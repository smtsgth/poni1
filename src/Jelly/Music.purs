-- | ## How the music plays
-- |
-- | Nothing is recorded: a song (`Songs.purs`) is a set of numbers and rhythm patterns, and
-- | `Compose.arrange` turns it into a list of sections (intro, themes, bridge, ending).
-- | The player here steps through it one sixteenth note at a time. `tick` (called every
-- | `tickMs`) schedules every step that falls within the next `lookAhead` on the audio clock
-- | (`Sound.now`), which keeps the timing exact even if the page stutters; `playStep` then
-- | starts the drums, bass, chords, arpeggio and melody of that step.
-- | A bar has `stepsPerBar` steps; a section is `bars` bars; the song ends when all sections
-- | are done, and after `songGapMs` the next song starts (or the same one, in one-song mode).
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
  , tickMs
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
import Jelly.Music.Compose (Part(..), Sec, arrange, ch, chordAt, chordSemis, degreesPerOctave, fdiv, introBars, octave, scaleOf, semi, songSeconds, stepsPerBar, stepsPerBeat)
import Jelly.Music.Songs (Song, songs)
import Jelly.Sound as A

-- ---- timing ----

-- | How often (ms) `tick` should be called.
tickMs :: Int
tickMs = 25

-- | Notes are scheduled this far (s) ahead of the audio clock.
lookAhead :: Number
lookAhead = 0.2

-- | A song starts this long (s) after its instruments are loaded, and the next one this
-- | long (ms) after it ends.
startDelay :: Number
startDelay = 0.1

songGapMs :: Int
songGapMs = 1500

-- ---- the arrangement and mix ----

-- | Loudness (0-1) of each part of the music, and where it sits between the speakers
-- | (pan: -1 left to 1 right). The drums are full volume unless noted.
mix ::
  { kick :: Number, snare :: Number, hat :: Number, softHat :: Number
  , bass :: Number, quietBass :: Number
  , chord :: Number, quietChord :: Number, chordPan :: Number
  , pad :: Number, padPan :: Number, ending :: Number
  , arp :: Number, arpPan :: Number
  , lead :: Number, leadPan :: Number, solo :: Number, double :: Number, doublePan :: Number
  }
mix =
  { kick: 1.0, snare: 1.0, hat: 1.0, softHat: 0.6 -- `softHat`: the off-beats
  , bass: 0.85, quietBass: 0.6 -- the bridge is quieter
  , chord: 0.55, quietChord: 0.45, chordPan: -0.25 -- quieter in the intro and ending
  , pad: 0.5, padPan: 0.2, ending: 0.6 -- the held pad, and the last chord
  , arp: 0.3, arpPan: 0.35
  , lead: 0.8, leadPan: 0.1, solo: 0.7, double: 0.35, doublePan: -0.1 -- the second instrument, alone or doubling
  }

-- | How much of its written length a note is held, so that notes do not run together
-- | (the arpeggio's length is in steps).
held :: { bass :: Number, chord :: Number, arp :: Number, melody :: Number }
held = { bass: 0.9, chord: 0.85, arp: 1.5, melody: 0.92 }

-- | Seconds that the last bass note and chord ring on.
ringOut :: { bass :: Number, chord :: Number }
ringOut = { bass: 2.0, chord: 2.2 }

-- | The longest a comping chord is held, in steps.
maxChordSteps :: Int
maxChordSteps = 4

-- | The arpeggio joins the main themes from the `arpFrom`th time on (counting from 0), and
-- | the second instrument doubles the melody on every `doubleEvery`th of them.
arpFrom :: Int
arpFrom = 2

doubleEvery :: Int
doubleEvery = 3

-- | The chord notes the arpeggio plays, one for each eighth note.
arpOrder :: Array Int
arpOrder = [ 0, 1, 2, 1, 2, 1, 0, 1 ]

-- | A perfect fifth in semitones; chords above `voiceTop` above the key drop an octave.
fifth :: Int
fifth = 7

voiceTop :: Int
voiceTop = 9

-- | The dominant chord and the seventh degree of the scale (raised over that chord in a
-- | minor key, as usual in a cadence).
dominant :: Int
dominant = 5

leadingTone :: Int
leadingTone = 6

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

-- | Start song `i`: load its instruments first (showing "loading"), then begin shortly after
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
              Ref.write cur { playing = true, secs = arrange s, si = 0, bar = 0, step = 0, nextT = t + startDelay } ref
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

-- | Schedule notes slightly ahead of the audio clock. Call every `tickMs`.
tick :: Ref MState -> (String -> Effect Unit) -> Effect Unit
tick ref notify = do
  st <- Ref.read ref
  when st.playing $ case songs !! st.idx of
    Nothing -> pure unit
    Just s -> do
      t <- A.now
      let sd = 60.0 / s.bpm / toNumber stepsPerBeat
      loop s sd (t + lookAhead)
  where
  loop s sd horizon = do
    st <- Ref.read ref
    when (st.playing && st.nextT < horizon) do
      case st.secs !! st.si of
        Nothing -> pure unit
        Just sec -> playStep s sec st.bar st.step st.nextT sd
      let
        step' = st.step + 1
        wrapStep = step' == stepsPerBar
        bar' = if wrapStep then st.bar + 1 else st.bar
        secBars = fromMaybe introBars (map _.bars (st.secs !! st.si))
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
      after songGapMs do
        cur <- Ref.read ref
        when (cur.token == tok) $ play ref notify n

-- | Everything that sounds on one step `step` of bar `bar` of a section, at time `t`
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
    t2 = t + (if step `mod` stepsPerBeat == stepsPerBeat / 2 then s.swing * sd else 0.0)
    full = x.t == PartA || x.t == PartB
    brk = x.t == PartC
    edge = x.t == Intro || x.t == Outro
    lastBar = x.t == Outro && bar == introBars - 1
    at p = ch p step
    runLen p = (foldl (\a i -> if a.done then a else if ch p i == '.' then a { n = a.n + 1 } else a { done = true }) { n: 1, done: false } ((step + 1) .. (stepsPerBar - 1))).n
    runLen' p = if step >= stepsPerBar - 1 then 1 else runLen p
  -- drums
  if lastBar then when (step == 0) (A.drum A.Kick t mix.kick)
  else do
    when (at s.hat == 'x' && not (brk && step `mod` stepsPerBeat /= 0)) $ A.drum A.Hat t2 (if step `mod` stepsPerBeat /= 0 then mix.softHat else mix.hat)
    when (not edge && at s.kick == 'x' && not (brk && step `mod` (2 * stepsPerBeat) /= 0)) $ A.drum A.Kick t mix.kick
    when (full && at s.snare == 'x') $ A.drum A.Snare t mix.snare
  -- bass, two octaves below
  let bt = at s.bassP
  when (bt /= '.' && not (lastBar && step /= 0)) do
    let
      base = s.key - 2 * octave + x.tr
      r = cs0 `mod` octave
      off = case bt of
        '5' -> fifth
        '8' -> octave
        '3' -> fromMaybe 4 (cs !! 1) - cs0
        _ -> 0
    A.note s.bass (base + r + off) t2 (if lastBar then ringOut.bass else toNumber (runLen' s.bassP) * sd * held.bass) (if brk then mix.quietBass else mix.bass) 0.0
  -- chords
  let
    voices = map (\v -> let n = key + v in if n > key + voiceTop then n - octave else n) (if s.seventh then cs else take 3 cs)
  when (not brk && not lastBar && at s.comp == 'x') do
    let len = min maxChordSteps (runLen' s.comp)
    for_ voices \n -> A.note s.chord n t2 (toNumber len * sd * held.chord) (if edge then mix.quietChord else mix.chord) mix.chordPan
  when (s.pad /= "" && step == 0 && (brk || full)) $ for_ voices \n -> A.note s.pad n t (toNumber stepsPerBar * sd) mix.pad mix.padPan
  when (lastBar && step == 0) $ for_ voices \n -> A.note (if s.pad /= "" then s.pad else s.chord) n t ringOut.chord mix.ending 0.0
  -- arpeggio, on every eighth note
  when (step `mod` 2 == 0 && (x.t == PartB || (x.t == PartA && x.n >= arpFrom))) do
    let
      j = fromMaybe 0 (arpOrder !! ((step / 2) `mod` length arpOrder))
      v = fromMaybe 0 (cs !! (j `mod` max 1 (length cs)))
    A.note s.arp (key + octave + v) t2 (sd * held.arp) mix.arp mix.arpPan
  -- melody
  case M.lookup (bar * stepsPerBar + step) x.mel of
    Nothing -> pure unit
    Just m -> do
      let
        sc = scaleOf s.minor
        lead7 = s.minor && deg == dominant && (m.d - degreesPerOctave * fdiv m.d degreesPerOctave) == leadingTone
        semis = semi sc m.d + (if lead7 then 1 else 0)
        dur = toNumber m.len * sd * held.melody
      if brk then A.note s.alt (key + octave * s.altOct + semis) t2 dur mix.solo 0.0
      else do
        A.note s.lead (key + octave * s.leadOct + semis) t2 dur mix.lead mix.leadPan
        when ((x.t == PartA && x.n `mod` doubleEvery == doubleEvery - 1) || lastBar) $ A.note s.alt (key + octave * s.altOct + semis) t2 dur mix.double mix.doublePan
