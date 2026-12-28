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
import Data.FoldableWithIndex (foldlWithIndex)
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

-- | A theme is this many bars, in four phrases (`Phrase`).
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
    -- every other degree of the scale, from the root up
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

-- | What the bars of a theme do, two by two: they set out a motif, move it to another chord, bring
-- | it back as it was, and come to a close.
data Phrase = Motif | Moved | Again | Close

-- | How many bars each of them has.
phraseBars :: Int
phraseBars = themeBars / 4

-- | The phrase that bar `bar` of a theme (from 0) belongs to.
phraseOf :: Int -> Phrase
phraseOf bar = case bar / phraseBars of
  0 -> Motif
  1 -> Moved
  2 -> Again
  _ -> Close

-- | The melody of a theme over the chords `prog`, drawn from `seed` and ending on the degree
-- | `endDeg`; `alt` gives it another close, for a theme that comes again.
genMelody :: Song -> Array (Array Int) -> Int -> Int -> Boolean -> M.Map Int MNote
-- Going along, `d` is the degree sounded last, `motif` the degrees of the first phrase, `shift` how
-- far they are moved, and `k` which of them comes next.
genMelody s prog seed endDeg alt = (foldl oneBar begin (0 .. (themeBars - 1))).notes
  where
  -- what is drawn first: three rhythms of a bar, and the degree the melody starts from
  Tuple c0 s1 = pick s.cad s.cells seed
  Tuple c1 s2 = pick s.cad s.cells s1
  Tuple c6 s3 = pick s.cad s.cells s2
  Tuple d0 s4 = pick 0 firstDegrees s3
  begin = { seed: s4, d: d0, motif: [], shift: 0, k: 0, notes: M.empty }

  -- the rhythm of each bar: two cells by turns, a third before the end, then the cadence
  rhythms = [ c0, c1, c0, c1, c0, c1, c6, s.cad ]

  -- the degrees of the root, third and fifth of the chord at a step of a bar
  tones bar step = let deg = chordAt prog bar step in [ deg - 1, deg + 1, deg + 3 ]

  -- one bar: make ready for the phrase if it begins here, then add the notes of its rhythm
  oneBar st bar =
    let
      phrase = phraseOf bar
      -- (a phrase of two bars is begun in its first)
      ready = if bar `mod` phraseBars == 0 then beginPhrase phrase bar st else st
      notes = cellEv (fromMaybe s.cad (rhythms !! bar))
      isLast i = bar == themeBars - 1 && i == length notes - 1
    in
      foldlWithIndex (\i acc note -> addNote (isLast i) phrase bar acc note) ready notes

  beginPhrase phrase bar st = case phrase of
    Motif -> st
    -- moved so that it begins on a note of the chord here
    Moved -> let first = fromMaybe 0 (st.motif !! 0) in st { shift = near first (tones bar 0) - first, k = 0 }
    Again -> st { k = 0 }
    -- a theme that comes again draws other numbers for its close
    Close -> if alt then st { seed = seed * 7 + 99 } else st

  addNote isLast phrase bar st (Tuple step len) =
    -- the very last note is the one the theme ends on, held for half a bar at least
    if isLast then put (max len (stepsPerBar / 2)) (near st.d [ endDeg ]) st
    else case phrase of
      Motif -> let new = fresh in put len new.d st { seed = new.seed, motif = snoc st.motif new.d }
      -- the motif moved, set right on the beats
      Moved -> let base = clampD (fromMaybe 0 (st.motif !! st.k) + st.shift) in put len (if onBeat then near base chord else base) next
      Again -> put len (fromMaybe st.d (st.motif !! st.k)) next
      Close -> let new = fresh in put len new.d st { seed = new.seed }
    where
    onBeat = step `mod` stepsPerBeat == 0
    chord = tones bar step
    -- the motif's next note has been used
    next = st { k = st.k + 1 }
    -- a new note: a leap to a note of the chord on a beat, a step between beats
    fresh =
      let
        Tuple by seed' = pick 0 (if onBeat then leaps else steps) st.seed
      in
        { seed: seed', d: if onBeat then near (st.d + by) chord else clampD (st.d + by) }
    put held d to = to { d = d, notes = M.insert (bar * stepsPerBar + step) { len: held, d } to.notes }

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
    -- a bar in seconds, and the whole song in bars
    barSec = barBeatSeconds / s.bpm
    total = round (s.len / barSec)
    -- a section without chords and melody yet
    blank t b = { t, bars: b, n: 0, tr: 0, prog: [], mel: M.empty }
    -- add theme `k` of the form, over and over, while there is room for it and the ending; `cnt`
    -- counts how often each part has come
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
