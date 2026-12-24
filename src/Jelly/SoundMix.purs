-- | How the game sounds: the effect beeps, the drums, each instrument's level and release,
-- | and how the music's parts are balanced. The sound engine is `Jelly.Sound` and the music
-- | player `Jelly.Music`; the songs are in `Jelly.Music.Songs` and the starting volumes in
-- | `Jelly.Config`.
module Jelly.SoundMix where

import Prelude

-- ---- effect beeps ----

data Wave = Sine | Triangle | Square

-- | A short effect: pitch (Hz), length (s), wave shape, loudness (0-1) and a pitch slide
-- | (the pitch glides to `hz` x `slide` over the length; 0 = none).
type Beep = { hz :: Number, sec :: Number, wave :: Wave, vol :: Number, slide :: Number }

moveSound :: Beep
moveSound = { hz: 330.0, sec: 0.04, wave: Triangle, vol: 0.04, slide: 0.0 }

turnSound :: Beep
turnSound = { hz: 520.0, sec: 0.06, wave: Sine, vol: 0.05, slide: 1.4 }

lockSound :: Beep
lockSound = { hz: 180.0, sec: 0.1, wave: Sine, vol: 0.08, slide: 0.6 }

garbageSound :: Beep
garbageSound = { hz: 120.0, sec: 0.25, wave: Square, vol: 0.05, slide: 0.5 }

loseSound :: Beep
loseSound = { hz: 300.0, sec: 0.5, wave: Triangle, vol: 0.08, slide: 0.3 }

-- | A chain link plays the notes of `chainChord` (semitones) one after another,
-- | `chainNoteGapMs` apart, the whole chord rising by `chainRise` semitones a link.
chainChord :: Array Int
chainChord = [ 0, 4, 7, 12 ]

chainNoteGapMs :: Int
chainNoteGapMs = 55

chainRise :: Int
chainRise = 2

-- | The pitch the chord is built on (Hz) and each of its notes.
chainBaseHz :: Number
chainBaseHz = 440.0

chainNote :: Number -> Beep
chainNote hz = { hz, sec: 0.12, wave: Sine, vol: 0.07, slide: 0.0 }

-- | The beep that lets the player hear the effects volume while setting it.
volumeTest :: Beep
volumeTest = { hz: 660.0, sec: 0.12, wave: Sine, vol: 0.2, slide: 1.5 }

-- ---- drums ----

-- | The kick: a sine falling from `from` to `to` Hz over `sweep` s, fading over `decay` s.
kickSound :: { from :: Number, to :: Number, sweep :: Number, vol :: Number, decay :: Number, length :: Number }
kickSound = { from: 140.0, to: 42.0, sweep: 0.13, vol: 0.9, decay: 0.3, length: 0.32 }

-- | The snare and hat are high-passed noise (`cutoff` Hz) fading over `decay` s.
type NoiseHit = { decay :: Number, cutoff :: Number, vol :: Number }

snareNoise :: NoiseHit
snareNoise = { decay: 0.16, cutoff: 1200.0, vol: 0.4 }

hatNoise :: NoiseHit
hatNoise = { decay: 0.045, cutoff: 7000.0, vol: 0.13 }

-- | The body of the snare: a short triangle tone under the noise.
snareBody :: { hz :: Number, vol :: Number, decay :: Number, length :: Number }
snareBody = { hz: 190.0, vol: 0.25, decay: 0.08, length: 0.1 }

-- ---- instruments ----

-- | Release time (seconds) and loudness of each instrument.
instrument :: String -> { rel :: Number, lv :: Number }
instrument = case _ of
  "marimba" -> { rel: 0.15, lv: 0.9 }
  "glockenspiel" -> { rel: 0.5, lv: 0.35 }
  "flute" -> { rel: 0.12, lv: 0.75 }
  "vibraphone" -> { rel: 0.6, lv: 0.7 }
  "music_box" -> { rel: 0.6, lv: 0.55 }
  "steel_drums" -> { rel: 0.25, lv: 0.75 }
  "trumpet" -> { rel: 0.1, lv: 0.55 }
  "pizzicato_strings" -> { rel: 0.12, lv: 0.6 }
  "electric_piano_1" -> { rel: 0.35, lv: 0.5 }
  "acoustic_guitar_nylon" -> { rel: 0.3, lv: 0.6 }
  "string_ensemble_1" -> { rel: 0.5, lv: 0.3 }
  "acoustic_bass" -> { rel: 0.08, lv: 1.0 }
  "slap_bass_1" -> { rel: 0.06, lv: 0.75 }
  _ -> { rel: 0.15, lv: 1.0 }

-- ---- the music ----

-- | The music bus's compressor: above the threshold (dB), the loudness rises `ratio` times less.
compThreshold :: Number
compThreshold = -16.0

compRatio :: Number
compRatio = 4.0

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

-- | Chord notes higher than this above the key (in semitones) are played an octave down.
voiceTop :: Int
voiceTop = 9

-- | The arpeggio joins the main themes from the `arpFrom`th time on (counting from 0), and
-- | the second instrument doubles the melody on every `doubleEvery`th of them.
arpFrom :: Int
arpFrom = 2

doubleEvery :: Int
doubleEvery = 3

-- | The chord notes the arpeggio plays, one for each eighth note.
arpOrder :: Array Int
arpOrder = [ 0, 1, 2, 1, 2, 1, 0, 1 ]

-- | The pause (ms) after a song before the next one starts.
songGapMs :: Int
songGapMs = 1500
