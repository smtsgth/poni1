-- | How the game sounds: the effect beeps, the drums, each instrument's level and release,
-- | and how the music's parts are balanced. The sound engine is `Jelly.Sound` and the music
-- | player `Jelly.Music`; the songs are in `Jelly.Songs` and the starting volumes in
-- | `Jelly.Config`. This module says what each value means; the values are in
-- | `data/sounds.json`, and the instruments' recorded notes in `sounds/`.
module Jelly.SoundMix where

import Prelude

import Data.Array (find)
import Data.Maybe (maybe)

-- ---- effect beeps ----

-- | "sine", "triangle", "square" or "sawtooth".
type Wave = String

-- | A short effect: pitch (Hz), length (s), wave shape, loudness (0-1) and a pitch slide
-- | (the pitch glides to `hz` x `slide` over the length; 0 = none).
type Beep = { hz :: Number, sec :: Number, wave :: Wave, vol :: Number, slide :: Number }

-- | The pair moves sideways.
foreign import moveSound :: Beep

-- | The pair turns.
foreign import turnSound :: Beep

-- | The pair is set down.
foreign import lockSound :: Beep

-- | Garbage falls on the board.
foreign import garbageSound :: Beep

-- | A board is lost.
foreign import loseSound :: Beep

-- | A chain link plays the notes of `chainChord` (semitones) one after another,
-- | `chainNoteGapMs` apart, the whole chord rising by `chainRise` semitones a link.
foreign import chainChord :: Array Int

-- | The time from one note to the next.
foreign import chainNoteGapMs :: Int

-- | How many semitones each further link is higher.
foreign import chainRise :: Int

-- | The pitch the chord is built on (Hz) and each of its notes.
foreign import chainBaseHz :: Number

-- | A note of the chord at a pitch.
chainNote :: Number -> Beep
chainNote hz = { hz, sec: c.sec, wave: c.wave, vol: c.vol, slide: c.slide }
  where
  c = chainNoteSound

-- | What those notes sound like.
foreign import chainNoteSound :: { sec :: Number, wave :: Wave, vol :: Number, slide :: Number }

-- | The beep that lets the player hear the effects volume while setting it.
foreign import volumeTest :: Beep

-- ---- drums ----

-- | The kick: a tone (`wave` is its shape, as Web Audio names them) falling from `from` to `to` Hz over `sweep` s, fading over `decay` s.
foreign import kickSound :: { wave :: String, from :: Number, to :: Number, sweep :: Number, vol :: Number, decay :: Number, length :: Number }

-- | What is done to the noise of the snare and hat, as Web Audio names it: "highpass" leaves out
-- | what is lower than the `cutoff`.
foreign import noiseFilter :: String

-- | The snare and hat are such noise (`cutoff` in Hz) fading over `decay` s.
type NoiseHit = { decay :: Number, cutoff :: Number, vol :: Number }

-- | The noise of the snare.
foreign import snareNoise :: NoiseHit

-- | The noise of the hat.
foreign import hatNoise :: NoiseHit

-- | The body of the snare: a short tone under the noise.
foreign import snareBody :: { wave :: String, hz :: Number, vol :: Number, decay :: Number, length :: Number }

-- ---- instruments ----

-- | Release time (seconds) and loudness of each instrument.
type Instrument = { name :: String, rel :: Number, lv :: Number }

-- | The instruments that are set apart from the rest.
foreign import instruments :: Array Instrument

-- | The same for an instrument that is not among them.
foreign import otherInstrument :: { rel :: Number, lv :: Number }

-- | How an instrument sounds, by its name.
instrument :: String -> { rel :: Number, lv :: Number }
instrument name = maybe otherInstrument (\i -> { rel: i.rel, lv: i.lv }) (find (\i -> i.name == name) instruments)

-- ---- the music ----

-- | The music bus's compressor: above the threshold (dB), the loudness rises `ratio` times less.
foreign import compThreshold :: Number

-- | That ratio.
foreign import compRatio :: Number

-- | Loudness (0-1) of each part of the music, and where it sits between the speakers
-- | (pan: -1 left to 1 right). The drums are full volume unless noted.
foreign import mix ::
  { kick :: Number, snare :: Number, hat :: Number, softHat :: Number
  , bass :: Number, quietBass :: Number
  , chord :: Number, quietChord :: Number, chordPan :: Number
  , pad :: Number, padPan :: Number, ending :: Number
  , arp :: Number, arpPan :: Number
  , lead :: Number, leadPan :: Number, solo :: Number, double :: Number, doublePan :: Number
  }

-- | How much of its written length a note is held, so that notes do not run together
-- | (the arpeggio's length is in steps).
foreign import held :: { bass :: Number, chord :: Number, arp :: Number, melody :: Number }

-- | Seconds that the last bass note and chord ring on.
foreign import ringOut :: { bass :: Number, chord :: Number }

-- | The longest a comping chord is held, in steps.
foreign import maxChordSteps :: Int

-- | Chord notes higher than this above the key (in semitones) are played an octave down.
foreign import voiceTop :: Int

-- | The arpeggio joins the main themes from the `arpFrom`th time on (counting from 0), and
-- | the second instrument doubles the melody on every `doubleEvery`th of them.
foreign import arpFrom :: Int

-- | Which of the main themes have the melody doubled.
foreign import doubleEvery :: Int

-- | The chord notes the arpeggio plays, one for each eighth note.
foreign import arpOrder :: Array Int

-- | The pause (ms) after a song before the next one starts.
foreign import songGapMs :: Int

-- ---- timing ----

-- | How often (ms) the music looks whether there are notes to schedule (`Music.tick`).
foreign import tickMs :: Int

-- | Notes are scheduled this far (s) ahead of the audio clock. It must be longer than `tickMs`, and
-- | by enough to bridge a page that is busy for a moment.
foreign import lookAhead :: Number

-- | A song starts this long (s) after its instruments are loaded.
foreign import startDelay :: Number

-- | A volume ramp ends here: an exponential ramp cannot reach 0.
foreign import silence :: Number

-- | A sound is stopped this long (s) after it has faded out.
foreign import stopTail :: Number

-- | A sampled note is stopped this long (s) after its release ends.
foreign import releaseTail :: Number

-- | Seconds of noise made once for the snare and hat.
foreign import noiseSeconds :: Number
