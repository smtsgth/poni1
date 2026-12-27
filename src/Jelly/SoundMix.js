// The values of this module: data/sounds.json. What each means is in SoundMix.purs.
import sounds from "../../data/sounds.json" with { type: "json" };

export const {
  moveSound, turnSound, lockSound, garbageSound, loseSound, chainChord, chainNoteGapMs, chainRise,
  chainBaseHz, chainNoteSound, volumeTest, kickSound, noiseFilter, snareNoise, hatNoise, snareBody,
  instruments, otherInstrument, compThreshold, compRatio, mix, held, ringOut, maxChordSteps,
  voiceTop, arpFrom, doubleEvery, arpOrder, songGapMs,
  tickMs, lookAhead, startDelay, silence, stopTail, releaseTail, noiseSeconds
} = sounds;
