-- | The five songs, and how a song is composed. Nothing is recorded: a song is a set of
-- | numbers and rhythm patterns (tempo, key, instruments, chord progressions; `songs`), and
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
  , scaleOf, semi, chordSemis, chordAt, fdiv, degreesPerOctave, octave
  ) where

import Prelude

import Data.Array (filter, foldl, length, mapWithIndex, snoc, (!!), (..))
import Data.Int (floor, round, toNumber)
import Data.Map as M
import Data.Maybe (fromMaybe)
import Data.String.CodeUnits (charAt)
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

-- | A progression with one chord per bar.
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

-- ---- time and pitch ----

-- | A bar is `stepsPerBar` sixteenth notes, a beat `stepsPerBeat` of them.
stepsPerBar :: Int
stepsPerBar = 16

stepsPerBeat :: Int
stepsPerBeat = 4

-- | A bar's four beats times the seconds in a minute: divided by the tempo, the length
-- | of a bar in seconds.
barBeatSeconds :: Number
barBeatSeconds = 240.0

degreesPerOctave :: Int
degreesPerOctave = 7

octave :: Int
octave = 12

-- ---- the form of a song ----

-- | The intro and the ending are `introBars` long, a theme `themeBars`.
introBars :: Int
introBars = 4

themeBars :: Int
themeBars = 8

-- | The parts of the themes in order (as many as fit in the song's length).
form :: Array Part
form = [ PartA, PartA, PartB, PartA, PartC, PartB, PartA, PartA ]

-- | The share of the song after which it is transposed up (if the song asks for it).
modulateFrom :: Number
modulateFrom = 0.7

-- ---- the melody ----

-- | The pitches a melody keeps within (degrees).
lowestDegree :: Int
lowestDegree = -3

highestDegree :: Int
highestDegree = 11

-- ---- music theory ----

-- | The semitones of the scale: natural minor or major.
scaleOf :: Boolean -> Array Int
scaleOf minor = if minor then [ 0, 2, 3, 5, 7, 8, 10 ] else [ 0, 2, 4, 5, 7, 9, 11 ]

-- | Division that rounds down (also for negative numbers).
fdiv :: Int -> Int -> Int
fdiv a b = floor (toNumber a / toNumber b)

-- | Semitones above the key for scale degree `d` (any integer).
semi :: Array Int -> Int -> Int
semi sc d = fromMaybe 0 (sc !! (d - degreesPerOctave * fdiv d degreesPerOctave)) + octave * fdiv d degreesPerOctave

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
    map (\k -> let s = fromMaybe 0 (on !! k) in Tuple s (min maxNoteSteps (fromMaybe stepsPerBar (on !! (k + 1)) - s))) (0 .. (length on - 1))
  where
  -- a note rings on to the next one, but no longer than half a bar
  maxNoteSteps = stepsPerBar / 2

type MNote = { len :: Int, d :: Int }

type GenSt = { seed :: Int, d :: Int, motif :: Array Int, shift :: Int, k :: Int, notes :: M.Map Int MNote }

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
    foldl (\b c -> if absI (c - v) < absI (b - v) then c else b) (fromMaybe v (cands !! 0)) cands
  where
  absI n = if n < 0 then -n else n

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
            strong = step `mod` stepsPerBeat == 0
          in
            if bar == 7 && i == nEv - 1 then
              let nd = near st.d [ endDeg ] in add st step (max len (stepsPerBar / 2)) nd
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
          add stt stp ln nd = stt { d = nd, notes = M.insert (bar * stepsPerBar + stp) { len: ln, d: nd } stt.notes }
      in
        foldl doEv st2 (map (\i -> Tuple i (fromMaybe (Tuple 0 stepsPerBeat) (evs !! i))) (0 .. (nEv - 1)))
    final = foldl doBar { seed: s4, d: d0, motif: [], shift: 0, k: 0, notes: M.empty } (0 .. (themeBars - 1))
  in
    final.notes

-- ---- arrangement ----

-- | Parts of the form: intro, main theme, second theme, bridge, ending.
data Part = Intro | PartA | PartB | PartC | Outro

derive instance eqPart :: Eq Part
derive instance ordPart :: Ord Part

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
        t = fromMaybe PartA (form !! (k `mod` length form))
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
  -- the ending: IV V I I, with the key note held through the last bar
  Outro -> x { prog = p1 [ 4, 5, 1, 1 ], mel = M.singleton ((introBars - 1) * stepsPerBar) { len: stepsPerBar, d: degreesPerOctave } }
  PartB -> theme s.progB 2 4 false
  PartC -> theme s.progC 3 4 false
  PartA -> theme s.progA 1 0 (x.n `mod` 2 == 1)
  where
  -- each theme has its own seed (`code`) and the degree its melody ends on
  theme prog code endDeg alt = x { prog = prog, mel = genMelody s prog (s.seed * 10 + code) endDeg alt }

-- | How long the song runs, in seconds (shown in the song list).
songSeconds :: Song -> Number
songSeconds s = toNumber (foldl (\a x -> a + x.bars) 0 (arrange s)) * barBeatSeconds / s.bpm
