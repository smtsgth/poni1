-- | Background music: the player of the five songs (`Jelly.Songs`), which run 5-7 minutes on
-- | sampled instruments.
-- |
-- | It steps through a song's sections one sixteenth note at a time. `tick` (called every
-- | `tickMs`) schedules every step that falls within the next `lookAhead` on the audio clock
-- | (`Sound.now`), which keeps the timing exact even if the page stutters; `playStep` then
-- | starts the drums, bass, chords, arpeggio and melody of that step.
-- | A bar has `stepsPerBar` steps; a section is `bars` bars; the song ends when all sections
-- | are done, and after `songGapMs` the next song starts (or the same one, in one-song mode).
-- | `token` numbers each start, so that a late "instruments loaded" or "song ended"
-- | answer from an older start is ignored. How loud each part is, how long its notes are
-- | held and when the parts join are set in `Jelly.SoundMix`.
module Jelly.Music
  ( Player, MState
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

import Data.Array (filter, length, take, takeWhile, (!!), (..))
import Data.Foldable (for_)
import Data.Int (fromString, toNumber)
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Dom (after)
import Jelly.Songs (Part(..), Sec, Song, arrange, ch, chordAt, chordSemis, degreesPerOctave, introBars, octave, scaleOf, semi, songSeconds, songs, stepsPerBar, stepsPerBeat)
import Jelly.Sound as A
import Jelly.SoundMix (arpFrom, arpOrder, doubleEvery, held, lookAhead, maxChordSteps, mix, ringOut, songGapMs, startDelay, voiceTop)
import Jelly.Text as T

-- ---- harmony ----

-- | A perfect fifth in semitones.
fifth :: Int
fifth = 7

-- | The dominant chord, by its degree in the scale.
dominant :: Int
dominant = 5

-- | The seventh degree of the scale, counted from 0. Over the dominant chord it is raised in a
-- | minor key, as usual in a cadence.
leadingTone :: Int
leadingTone = 6

-- | The songs for the menu: their names and how long they run.
songTitles :: Array { name :: String, seconds :: Number }
songTitles = map (\s -> { name: s.name, seconds: songSeconds s }) songs

-- ---- player ----

-- | What to play: every song in turn (`AllSongs`), one song on repeat, or none. Saved as
-- | "seq", the song number, or "off".
data Bgm = AllSongs | OneSong Int | NoBgm

derive instance eqBgm :: Eq Bgm

-- | How a mode is written in storage and in the menu.
bgmCode :: Bgm -> String
bgmCode = case _ of
  AllSongs -> "seq"
  OneSong i -> show i
  NoBgm -> "off"

-- | Read it back; what is not known counts as all songs.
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

-- | A player: its state, and how it says what it is doing.
type Player = { state :: Ref MState, notify :: String -> Effect Unit }

-- | A player that is silent until `start`. `notify` is given what to show about the music.
newMusic :: Bgm -> (String -> Effect Unit) -> Effect Player
newMusic mode notify = { state: _, notify } <$> Ref.new { mode, idx: 0, playing: false, token: 0, secs: [], si: 0, bar: 0, step: 0, nextT: 0.0 }

-- | The instruments a song needs.
instsOf :: Song -> Array String
instsOf s = filter (_ /= "") [ s.lead, s.alt, s.chord, s.bass, s.arp, s.pad ]

-- | Start song `i`: load its instruments first (showing "loading"), then begin shortly after
-- | and quietly load the next song's instruments in the background.
play :: Player -> Int -> Effect Unit
play { state, notify } i = do
  st <- Ref.read state
  -- from now on what an earlier start still brings is out of date
  let tok = st.token + 1
  Ref.write st { token = tok, playing = false, idx = i } state
  rdy <- A.ready
  case songs !! i of
    Just s | rdy && st.mode /= NoBgm -> do
      notify (T.songLoading s.name)
      A.loadInsts (instsOf s)
        ( do
            cur <- Ref.read state
            -- (another song may have been chosen while the instruments were fetched)
            when (cur.token == tok) do
              t <- A.now
              Ref.write cur { playing = true, secs = arrange s, si = 0, bar = 0, step = 0, nextT = t + startDelay } state
              notify (T.songPlaying s.name)
              -- fetch what the song after this one needs, so that it can follow without a gap
              for_ (songs !! songAfter i) \next -> A.loadInsts (instsOf next) (pure unit) (pure unit)
        )
        (notify T.bgmFailed)
    _ -> pure unit

-- | The song that follows song `i` when all are played in turn.
songAfter :: Int -> Int
songAfter i = (i + 1) `mod` length songs

-- | Stop at once: a new token makes any scheduled "next song" do nothing.
stop :: Player -> Effect Unit
stop { state } = Ref.modify_ (\st -> st { token = st.token + 1, playing = false }) state

-- | Change the mode while the game runs (or before: it then starts when audio is ready).
setMode :: Player -> Bgm -> Effect Unit
setMode music m = do
  st <- Ref.read music.state
  Ref.write st { mode = m } music.state
  rdy <- A.ready
  case m of
    NoBgm -> do
      stop music
      music.notify T.bgmOff
    AllSongs -> when rdy $ play music (if st.playing then st.idx else 0)
    OneSong i -> when rdy $ play music i

-- | Called when a game starts (after audio is unlocked).
start :: Player -> Effect Unit
start music = do
  st <- Ref.read music.state
  when (st.mode /= NoBgm && not st.playing) $ setMode music st.mode

-- | Schedule notes slightly ahead of the audio clock. Call every `tickMs`.
tick :: Player -> Effect Unit
tick music@{ state } = do
  st <- Ref.read state
  when st.playing $ for_ (songs !! st.idx) \s -> do
    t <- A.now
    loop s (60.0 / s.bpm / toNumber stepsPerBeat) (t + lookAhead)
  where
  -- every step that begins before `horizon` is handed to the audio clock now, which plays it on
  -- time however late the next tick comes
  loop s sd horizon = do
    st <- Ref.read state
    when (st.playing && st.nextT < horizon) do
      for_ (st.secs !! st.si) \sec -> playStep s sec st.bar st.step st.nextT sd
      let next = (onwards st) { nextT = st.nextT + sd }
      if next.si >= length st.secs then finish next
      else do
        Ref.write next state
        loop s sd horizon
  -- the next step: in this bar, else in the next bar, else in the next section
  onwards st
    | st.step + 1 < stepsPerBar = st { step = st.step + 1 }
    | st.bar + 1 < maybe introBars _.bars (st.secs !! st.si) = st { step = 0, bar = st.bar + 1 }
    | otherwise = st { step = 0, bar = 0, si = st.si + 1 }
  -- the song is over: after a pause the next one, or the same again. `token` counts what has been
  -- started, so that the pause leads to nothing if other music was chosen meanwhile
  finish st = do
    let tok = st.token + 1
    Ref.write st { playing = false, token = tok } state
    when (st.mode /= NoBgm) do
      let n = if st.mode == AllSongs then songAfter st.idx else st.idx
      after songGapMs do
        cur <- Ref.read state
        when (cur.token == tok) $ play music n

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
  drums
  bass
  chords
  arpeggio
  melody
  where
  -- where in the song this is
  -- (`full`: a main theme, with everything playing)
  full = x.t == PartA || x.t == PartB
  bridge = x.t == PartC
  edge = x.t == Intro || x.t == Outro
  lastBar = x.t == Outro && bar == introBars - 1
  onBeat = step `mod` stepsPerBeat == 0
  swung = t + (if step `mod` stepsPerBeat == stepsPerBeat / 2 then s.swing * sd else 0.0)

  -- the key, and the chord with its root
  key = s.key + x.tr
  degree = chordAt x.prog bar step
  chord = chordSemis s degree
  root = fromMaybe 0 (chord !! 0)
  voices = map (\v -> let n = key + v in if n > key + voiceTop then n - octave else n) (if s.seventh then chord else take 3 chord)

  -- a pattern's mark for this step, and how many steps the note that begins here is held:
  -- the dots after it
  at pattern = ch pattern step
  runLen pattern = 1 + length (takeWhile (\i -> ch pattern i == '.') (if step + 1 < stepsPerBar then (step + 1) .. (stepsPerBar - 1) else []))

  drums
    -- the song ends on one stroke
    | lastBar = when (step == 0) (A.drum A.Kick t mix.kick)
    | otherwise = do
        when (at s.hat == 'x' && (onBeat || not bridge)) $ A.drum A.Hat swung (if onBeat then mix.hat else mix.softHat)
        when (not edge && at s.kick == 'x' && not (bridge && step `mod` (2 * stepsPerBeat) /= 0)) $ A.drum A.Kick t mix.kick
        when (full && at s.snare == 'x') $ A.drum A.Snare t mix.snare

  -- two octaves below
  bass = when (at s.bassP /= '.' && not (lastBar && step /= 0)) do
    let
      above = case at s.bassP of
        '5' -> fifth
        '8' -> octave
        '3' -> fromMaybe 4 (chord !! 1) - root
        _ -> 0
      dur = if lastBar then ringOut.bass else toNumber (runLen s.bassP) * sd * held.bass
    A.note s.bass (key - 2 * octave + root `mod` octave + above) swung dur (if bridge then mix.quietBass else mix.bass) 0.0

  chords = do
    -- short chords in the pattern's rhythm, but not in the bridge
    when (not bridge && not lastBar && at s.comp == 'x') do
      let len = min maxChordSteps (runLen s.comp)
      for_ voices \n -> A.note s.chord n swung (toNumber len * sd * held.chord) (if edge then mix.quietChord else mix.chord) mix.chordPan
    -- a held chord under the bar, if the song has an instrument for it
    when (s.pad /= "" && step == 0 && (bridge || full)) $ for_ voices \n -> A.note s.pad n t (toNumber stepsPerBar * sd) mix.pad mix.padPan
    -- the last chord, left to ring
    when (lastBar && step == 0) $ for_ voices \n -> A.note (if s.pad /= "" then s.pad else s.chord) n t ringOut.chord mix.ending 0.0

  -- on every eighth note
  arpeggio = when (step `mod` 2 == 0 && (x.t == PartB || (x.t == PartA && x.n >= arpFrom))) do
    let
      -- which note of the chord is next, up and down in a fixed order
      j = fromMaybe 0 (arpOrder !! ((step / 2) `mod` length arpOrder))
      v = fromMaybe 0 (chord !! (j `mod` max 1 (length chord)))
    A.note s.arp (key + octave + v) swung (sd * held.arp) mix.arp mix.arpPan

  melody = for_ (M.lookup (bar * stepsPerBar + step) x.mel) \m -> do
    let
      -- in a minor key the leading tone is raised over the dominant, as in its chord (`chordSemis`)
      raised = s.minor && degree == dominant && m.d `mod` degreesPerOctave == leadingTone
      tone = key + semi (scaleOf s.minor) m.d + (if raised then 1 else 0)
      dur = toNumber m.len * sd * held.melody
      -- the second instrument, in its own octave
      second level pan = A.note s.alt (tone + octave * s.altOct) swung dur level pan
    if bridge then second mix.solo 0.0
    else do
      A.note s.lead (tone + octave * s.leadOct) swung dur mix.lead mix.leadPan
      -- every so often it joins in on the main theme, and on the last note
      when ((x.t == PartA && x.n `mod` doubleEvery == doubleEvery - 1) || lastBar) $ second mix.double mix.doublePan
