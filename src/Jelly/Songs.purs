-- | The five songs, and how a song is composed. Nothing is recorded: a song is a set of
-- | numbers and rhythm patterns (tempo, key, instruments, chord progressions; `data/songs.json`), and
-- | `arrange` turns it into the list of sections that `Jelly.Music` plays.
-- |
-- | Pitches are kept as *scale degrees* (0 = the key note, 7 = an octave up) and turned
-- | into semitones only when played (`semi`), so one melody works in major or minor.
-- | A chord is given as a degree 1-7 of the scale and built from every second degree
-- | above it (`chordSemis`). A song is made of 8-bar themes whose melody is generated from
-- | the song's seed (`genMelody`), so a song always sounds the same.
module Jelly.Songs
  ( Song, songs, songSeconds
  , Part(..), Sec, MNote, arrange, introBars
  , stepsPerBar, stepsPerBeat, ch
  , scaleOf, semi, chordSemis, chordAt, degreesPerOctave, octave
  ) where

import Prelude

import Data.Array (drop, filter, foldl, length, mapWithIndex, snoc, zipWith, (!!), (..))
import Data.Int (floor, round, toNumber)
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (charAt)
import Data.Ord (abs)
import Data.Tuple (Tuple(..))
import Jelly.Core (nextRand)

-- ---- the songs ----

-- | Patterns are 16 steps per bar; "x" marks a hit, "." a rest.
type Song =
  { name :: String, bpm :: Number, key :: Int, minor :: Boolean, len :: Number, seed :: Int
  , swing :: Number, modu :: Int, leadOct :: Int, seventh :: Boolean
  , lead :: String, alt :: String, altOct :: Int, chord :: String, bass :: String, arp :: String, pad :: String
  , progA :: Array (Array Int), progB :: Array (Array Int), progC :: Array (Array Int)
  , bassP :: String, comp :: String, kick :: String, snare :: String, hat :: String
  , cells :: Array String, cad :: String
  }

-- | The songs themselves (`data/songs.json`). In `progA` to `progC`, the chords of the three
-- | themes, each entry is a bar and holds the chords that share it.
foreign import songs :: Array Song

-- ---- time and pitch ----

-- | A bar is `stepsPerBar` sixteenth notes, a beat `stepsPerBeat` of them.
stepsPerBar :: Int
stepsPerBar = 16

-- | A beat is a quarter note, four sixteenths.
stepsPerBeat :: Int
stepsPerBeat = 4

-- | A bar's four beats times the seconds in a minute: divided by the tempo, the length
-- | of a bar in seconds.
barBeatSeconds :: Number
barBeatSeconds = 240.0

-- | Notes of the scale in an octave.
degreesPerOctave :: Int
degreesPerOctave = 7

-- | Semitones in an octave.
octave :: Int
octave = 12

-- ---- the form of a song ----

-- | A theme is this many bars; what `genMelody` does in each of them is written there.
themeBars :: Int
themeBars = 8

-- | The themes in order, "A", "B" or "C" (as many as fit in the song's length).
foreign import form :: Array String

-- | The chords of the ending, a bar each: its last one rings out. The intro is as long and has
-- | the first chords of theme A.
foreign import ending :: Array (Array Int)

-- | How many bars the intro has, and the ending.
introBars :: Int
introBars = length ending

-- | The share of the song after which it is transposed up (if the song asks for it).
foreign import modulateFrom :: Number

-- ---- the melody ----

-- | The pitches a melody keeps within (degrees).
foreign import lowestDegree :: Int

-- | The highest one.
foreign import highestDegree :: Int

-- | What a melody draws from, each as likely as it is often in the list: the degree it sets
-- | out from, how far it goes before it settles on a note of the chord (on a beat) and how
-- | far it steps between beats.
foreign import firstDegrees :: Array Int

-- | How far it goes before it settles.
foreign import leaps :: Array Int

-- | How far it steps between beats.
foreign import steps :: Array Int

-- | The degree the melody of each theme ends on.
foreign import lastDegrees :: { a :: Int, b :: Int, c :: Int }

-- ---- music theory ----

-- | The semitones of the scale: natural minor or major.
scaleOf :: Boolean -> Array Int
scaleOf minor = if minor then scales.minor else scales.major

-- | Each scale's notes as semitones above the key, one for each degree (`degreesPerOctave`).
foreign import scales :: { major :: Array Int, minor :: Array Int }

-- | Semitones above the key for scale degree `d` (any integer: `/` and `mod` round down).
semi :: Array Int -> Int -> Int
semi sc d = fromMaybe 0 (sc !! (d `mod` degreesPerOctave)) + octave * (d / degreesPerOctave)

-- | The notes of chord `deg` (1-7) in semitones: root, third, fifth (and seventh). In a
-- | minor key the chord on the fifth gets a raised third, as in the usual cadence.
chordSemis :: Song -> Int -> Array Int
chordSemis s deg =
  let
    r = deg - 1
    ds = if s.seventh then [ r, r + 2, r + 4, r + 6 ] else [ r, r + 2, r + 4 ]
    v = map (semi (scaleOf s.minor)) ds
  in
    mapWithIndex (\i n -> if s.minor && deg == 5 && i == 1 then n + 1 else n) v

-- | The chord (degree) sounding in bar `bar` at step `st` of a progression; a bar with
-- | two chords changes half-way.
chordAt :: Array (Array Int) -> Int -> Int -> Int
chordAt prog bar st =
  let
    a = fromMaybe [ 1 ] (prog !! (bar `mod` max 1 (length prog)))
    n = length a
  in
    fromMaybe 1 (a !! min (n - 1) (st * n / stepsPerBar))

-- | The mark at step `i` of a one-bar pattern ('.' outside it).
ch :: String -> Int -> Char
ch s i = fromMaybe '.' (charAt i s)

-- | The notes of a rhythm cell: (start step, length in steps) for each "x".
cellEv :: String -> Array (Tuple Int Int)
cellEv cell =
  let
    on = filter (\i -> ch cell i == 'x') (0 .. (stepsPerBar - 1))
  in
    zipWith (\start next -> Tuple start (min maxNoteSteps (next - start))) on (drop 1 on <> [ stepsPerBar ])
  where
  -- a note rings on to the next one, but no longer than half a bar
  maxNoteSteps = stepsPerBar / 2

-- | A note of a melody: how many steps it is held, and its degree of the scale.
type MNote = { len :: Int, d :: Int }

-- | Where the making of a melody stands: the random seed, the degree it is on, the degrees of
-- | the first two bars (the motif), how far those are shifted when they come again, which of
-- | them is next, and the notes so far by step.
type GenSt = { seed :: Int, d :: Int, motif :: Array Int, shift :: Int, k :: Int, notes :: M.Map Int MNote }

-- | One item of a list by chance (`dflt` if it is empty), and the next seed.
pick :: forall a. a -> Array a -> Int -> Tuple a Int
pick dflt xs seed =
  let
    Tuple s' v = nextRand seed
  in
    Tuple (fromMaybe dflt (xs !! floor (v * toNumber (length xs)))) s'

-- | The degree closest to `v` that belongs to the chord tones `ts` (in any octave), kept
-- | within the singable range.
near :: Int -> Array Int -> Int
near v ts =
  let
    octaves = map (_ * degreesPerOctave) [ -2, -1, 0, 1, 2 ]
    cands = filter (\c -> c >= lowestDegree && c <= highestDegree) (foldl (\a t -> a <> map (_ + t) octaves) [] ts)
  in
    foldl (\b c -> if abs (c - v) < abs (b - v) then c else b) (fromMaybe v (cands !! 0)) cands

-- | Keep a degree in the singable range: what goes over the edge is turned back by as much.
clampD :: Int -> Int
clampD v
  | v < lowestDegree = lowestDegree + (lowestDegree - v)
  | v > highestDegree = highestDegree - (v - highestDegree)
  | otherwise = v

-- | 8-bar melody: motif (bars 1-2), sequence (3-4), restatement (5-6), cadence (7-8).
genMelody :: Song -> Array (Array Int) -> Int -> Int -> Boolean -> M.Map Int MNote
genMelody s prog seed endDeg alt =
  let
    oneNote = "x..............." -- a bar with one note at its start
    Tuple c0 s1 = pick oneNote s.cells seed
    Tuple c1 s2 = pick oneNote s.cells s1
    Tuple c6 s3 = pick oneNote s.cells s2
    -- the degree the melody starts from
    Tuple d0 s4 = pick 4 firstDegrees s3
    -- the rhythm of each bar: two cells by turns, a third before the end, then the cadence
    rh = [ c0, c1, c0, c1, c0, c1, c6, s.cad ]
    -- the degrees of a chord's root, third and fifth
    tones deg = [ deg - 1, deg + 1, deg + 3 ]
    doBar st0 bar =
      let
        -- the second A draws other numbers for its last two bars
        st1 = if bar == 6 && alt then st0 { seed = seed * 7 + 99 } else st0
        -- bars 3-4 are the motif again, moved so that it begins on a note of their chord;
        -- bars 5-6 are the motif as it was
        st2 =
          if bar == 2 then st1 { shift = near (fromMaybe 0 (st1.motif !! 0)) (tones (chordAt prog 2 0)) - fromMaybe 0 (st1.motif !! 0), k = 0 }
          else if bar == 4 then st1 { k = 0 }
          else st1
        evs = cellEv (fromMaybe s.cad (rh !! bar))
        nEv = length evs
        doEv st (Tuple i (Tuple step len)) =
          let
            ts = tones (chordAt prog bar step)
            strong = step `mod` stepsPerBeat == 0
          in
            -- the very last note is the one the theme ends on, held for half a bar at least
            if bar == 7 && i == nEv - 1 then
              let nd = near st.d [ endDeg ] in add st step (max len (stepsPerBar / 2)) nd
            -- new notes: a leap to a note of the chord on a beat, a step between beats
            else if bar < 2 || bar >= 6 then
              let
                Tuple j s' = pick 0 (if strong then leaps else steps) st.seed
                nd = if strong then near (st.d + j) ts else clampD (st.d + j)
              in
                add (st { seed = s', motif = if bar < 2 then snoc st.motif nd else st.motif }) step len nd
            -- the motif moved, set right on the beats
            else if bar < 4 then
              let
                base = clampD (fromMaybe 0 (st.motif !! st.k) + st.shift)
                nd = if strong then near base ts else base
              in
                add (st { k = st.k + 1 }) step len nd
            else
              add (st { k = st.k + 1 }) step len (fromMaybe st.d (st.motif !! st.k))
          where
          add stt stp ln nd = stt { d = nd, notes = M.insert (bar * stepsPerBar + stp) { len: ln, d: nd } stt.notes }
      in
        foldl doEv st2 (mapWithIndex Tuple evs)
    final = foldl doBar { seed: s4, d: d0, motif: [], shift: 0, k: 0, notes: M.empty } (0 .. (themeBars - 1))
  in
    final.notes

-- ---- arrangement ----

-- | Parts of the form: intro, main theme, second theme, bridge, ending.
data Part = Intro | PartA | PartB | PartC | Outro

derive instance eqPart :: Eq Part
derive instance ordPart :: Ord Part

-- | A theme by its letter in `form`.
partOf :: Maybe String -> Part
partOf = case _ of
  Just "B" -> PartB
  Just "C" -> PartC
  _ -> PartA

-- | One section: its part, length in bars, how many times the part came before,
-- | transposition, chords per bar and melody notes by step.
type Sec = { t :: Part, bars :: Int, n :: Int, tr :: Int, prog :: Array (Array Int), mel :: M.Map Int MNote }

-- | The whole song as sections: an intro, then themes in the order of `form` (as many as
-- | fit in the song's length) and an ending. The last part is transposed up when the song
-- | asks for it (`modu`).
arrange :: Song -> Array Sec
arrange s =
  let
    barSec = barBeatSeconds / s.bpm
    total = round (s.len / barSec)
    blank t b = { t, bars: b, n: 0, tr: 0, prog: [], mel: M.empty }
    go acc bars cnt k =
      let
        t = partOf (form !! (k `mod` length form))
      in
        if bars + themeBars + introBars > total then acc
        else
          let
            n = fromMaybe 0 (M.lookup t cnt)
          in
            go (snoc acc (blank t themeBars) { n = n }) (bars + themeBars) (M.insert t (n + 1) cnt) (k + 1)
    body = go [ blank Intro introBars ] introBars M.empty 0
    secs = snoc body (blank Outro introBars)
    -- the last stretch of the song modulates up, when the song asks for it
    modulated pos = s.modu > 0 && toNumber pos >= toNumber total * modulateFrom
    withTr = (foldl (\a x -> { out: snoc a.out x { tr = if modulated a.pos then s.modu else 0 }, pos: a.pos + x.bars }) { out: [], pos: 0 } secs).out
  in
    map (prepare s) withTr

-- | Give a section its chords and melody (the second A gets a different tail, `alt`).
prepare :: Song -> Sec -> Sec
prepare s x = case x.t of
  Intro -> x { prog = map (\i -> fromMaybe [ 1 ] (s.progA !! i)) (0 .. (introBars - 1)) }
  -- the ending, with the key note held through the last bar
  Outro -> x { prog = ending, mel = M.singleton ((introBars - 1) * stepsPerBar) { len: stepsPerBar, d: degreesPerOctave } }
  PartB -> theme s.progB 2 lastDegrees.b false
  PartC -> theme s.progC 3 lastDegrees.c false
  PartA -> theme s.progA 1 lastDegrees.a (x.n `mod` 2 == 1)
  where
  -- each theme has its own seed (`code`) and the degree its melody ends on
  theme prog code endDeg alt = x { prog = prog, mel = genMelody s prog (s.seed * 10 + code) endDeg alt }

-- | How long the song runs, in seconds (shown in the song list).
songSeconds :: Song -> Number
songSeconds s = toNumber (foldl (\a x -> a + x.bars) 0 (arrange s)) * barBeatSeconds / s.bpm
