-- | The numbers that decide how the game plays: scoring and garbage, falling and
-- | locking, the CPUs' timing and their rules of thumb, and the limits of the choices in
-- | the menus. Change a value here and every part of the game that uses it follows.
-- | Values that only one part of the screen or the sound uses are named at the top of
-- | that module instead; the board's own shape is in `Jelly.Core`.
-- |
-- | The values under "what a board is worth" are also what the neural CPU's network was
-- | trained on top of, so changing them weakens trained weights.
module Jelly.Config where

import Prelude

import Data.Int (toNumber)

-- | What a slider offers: the least, the most and the step between.
type Range = { lo :: Number, hi :: Number, step :: Number }

-- ---- popping and scoring ----

-- | How many jellies of one colour must touch to pop.
groupSize :: Int
groupSize = 4

-- | Points for each popped jelly, before the bonuses multiply them.
pointsPerJelly :: Int
pointsPerJelly = 10

-- | The bonus for each chain number, from the first link on: 0, then 8, 16, 32, rising
-- | by 32 a link. Chains longer than the table get `chainBonusMax`.
chainBonus :: Array Int
chainBonus = [ 0, 8, 16, 32, 64, 96, 128, 160, 192, 224, 256, 288, 320, 352, 384, 416, 448, 480, 512 ]

chainBonusMax :: Int
chainBonusMax = 512

-- | A group bigger than `groupSize` adds its size less `groupSize - 1` to the bonus
-- | (2 for five, 3 for six, ...), up to this.
groupBonusMax :: Int
groupBonusMax = 10

-- | The bonus for the number of colours popped at once (0 to 5 of them).
colourBonus :: Array Int
colourBonus = [ 0, 0, 3, 6, 12, 24 ]

colourBonusMax :: Int
colourBonusMax = 24

-- | Points for each row of a hard drop, and of falling with the down key held.
hardDropPoints :: Int
hardDropPoints = 2

softDropPoints :: Int
softDropPoints = 1

-- ---- garbage and matches ----

-- | Points that send one garbage jelly.
pointsPerGarbage :: Int
pointsPerGarbage = 70

-- | At most this much garbage falls on a board at once.
garbageDropMax :: Int
garbageDropMax = 30

-- | Garbage falls from above the board, each jelly from up to this many rows higher.
garbageJitter :: Number
garbageJitter = 0.6

-- | 連鎖縛り off (every chain sends garbage), and the strictest one offered (the teacher
-- | CPU builds chains this long).
noMinChain :: Int
noMinChain = 1

maxMinChain :: Int
maxMinChain = 8

maxPlayers :: Int
maxPlayers = 4

-- ---- falling and locking (times in ms) ----

-- | How long cleared jellies take to vanish unless the player changes it, and what the
-- | slider offers.
popMs :: Number
popMs = 520.0

popRange :: Range
popRange = { lo: 0.0, hi: 1000.0, step: 20.0 }

-- | How long settling jellies take to fall one row unless the player changes it, and what the
-- | slider offers.
fallMs :: Number
fallMs = 150.0

fallRange :: Range
fallRange = { lo: 0.0, hi: 300.0, step: 10.0 }

-- | How fast settling jellies speed up (rows per ms, per ms, at the usual `fallMs`).
fallAccel :: Number
fallAccel = 0.00009

-- | How long the squash after landing takes to fade.
squashMs :: Number
squashMs = 420.0

-- | The falling pair takes `pairStartMs` a row at first and `pairLevelStepMs` less at
-- | each level, at best `pairMinMs`; `softDropMs` while the down key is held.
pairStartMs :: Number
pairStartMs = 800.0

pairLevelStepMs :: Number
pairLevelStepMs = 55.0

pairMinMs :: Number
pairMinMs = 120.0

softDropMs :: Number
softDropMs = 40.0

-- | The level goes up with time in a match and with points when playing alone.
levelEveryMs :: Number
levelEveryMs = 25000.0

levelEveryPoints :: Int
levelEveryPoints = 3000

maxSpeedLevel :: Int
maxSpeedLevel = 12

-- | A resting pair locks after this long (less with the down key held). Moving or turning
-- | it starts the wait again, up to `lockResets` times.
lockMs :: Number
lockMs = 500.0

softLockMs :: Number
softLockMs = 120.0

lockResets :: Int
lockResets = 15

-- ---- records ----

-- | How many games each ranking keeps.
rankingSize :: Int
rankingSize = 50

-- | In a replay, the share of a pair's time spent going across before it comes down.
replayMoveShare :: Number
replayMoveShare = 0.4

-- | How many characters of replays are kept at most (the browser's storage is small, and
-- | the neural CPU's weights live there too).
replayBudget :: Int
replayBudget = 1500000

-- | How many times faster a replay can be run.
replaySpeeds :: Array Int
replaySpeeds = [ 1, 2, 4 ]

-- | Chains are counted by length up to this; longer ones count with it.
chainCounts :: Int
chainCounts = 12

-- ---- CPUs ----

-- | How many sets of settings for the ordinary CPUs can be kept, and the longest name of one.
cpuSlots :: Int
cpuSlots = 10

cpuSlotNameMax :: Int
cpuSlotNameMax = 8

-- | The CPU strengths: three hand-made ones, the neural network, and the chain-building
-- | teacher (not offered in the menus).
weakLevel :: Int
weakLevel = 0

usualLevel :: Int
usualLevel = 1

strongLevel :: Int
strongLevel = 2

neuralLevel :: Int
neuralLevel = 3

teacherLevel :: Int
teacherLevel = 4

-- | The tactics CPU: it reads both boards and rates each place with a network that learnt
-- | from who won (`Jelly.Tactics`).
tacticLevel :: Int
tacticLevel = 5

-- | How many of the best places the tactics CPU looks into with the next pair, for each
-- | setting of the neural CPU's thinking (`thinkLight` .. `thinkBest`).
tacticLooks :: Array Int
tacticLooks = [ 0, 4, 8, 8 ]

-- | How much the looking ahead counts in the tactics' rating.
tacticMix :: Number
tacticMix = 0.5

-- | The ordinary CPUs with 戦術の目: how many places they look into with the next pair (if
-- | they look at it at all), and what their noise is divided by (the tactics' ratings are
-- | much smaller numbers than those of their rules of thumb).
tacticOrdinaryLooks :: Int
tacticOrdinaryLooks = 4

tacticNoiseScale :: Number
tacticNoiseScale = 20.0

-- | How hard the neural CPU thinks: no look-ahead, a little, more, or the teacher's way.
thinkLight :: Int
thinkLight = 0

thinkStrong :: Int
thinkStrong = 2

thinkBest :: Int
thinkBest = 3

-- | The quick CPUs (strong, neural, teacher) pause this long before moving, then press a
-- | key every `quickStepMs`.
quickPauseMs :: Number
quickPauseMs = 150.0

quickStepMs :: Number
quickStepMs = 55.0

-- | How a CPU plays. For the hand-made ones the player can change all of it, each strength on
-- | its own (`Jelly.Settings`); the neural CPU and the teacher only have the pauses and the drop.
type Traits =
  { delay :: Number -- the pause before it starts moving a pair (ms)
  , stepMs :: Number -- the time between its key presses (ms)
  , drop :: Int -- how the pair comes down once it is in place (`letFall` .. `dropAtOnce`)
  , noise :: Number -- randomness in its judgement
  , depth :: Int -- how many pairs ahead it reads (0: only the pair in hand)
  , nextChain :: Number -- how much the chains the pairs ahead could make count
  , nextLinks :: Number -- how much their neighbours of one colour count (times `links`)
  , nextLow :: Number -- how much the height they leave counts against them (times `low`)
  , aim :: Int -- the shortest chain it goes for (1: it pops whatever it can)
  , links :: Number -- how much neighbours of one colour count (1: as below)
  , low :: Number -- how much a tall or uneven stack counts against a board (1: as below)
  , danger :: Int -- from this height of the middle column it pops whatever it can (0: never by height)
  , tactics :: Int -- 1: it decides with the tactics' eyes instead of `aim`, `links`, `low` and `danger`
  }

-- | Whether such a CPU reads more than one pair ahead (and so goes for long chains).
readsFar :: Traits -> Boolean
readsFar t = t.depth > 1

-- | A pair that is in place falls by itself, falls with the down key held, or drops at once.
letFall :: Int
letFall = 0

pressDown :: Int
pressDown = 1

dropAtOnce :: Int
dropAtOnce = 2

-- | A CPU goes for chains of at least this many unless set otherwise: it takes what comes. One
-- | that goes for longer chains holds back until it has them.
usualAim :: Int
usualAim = 2

-- | The hand-made CPUs, in the order of their levels.
ordinaryTraits :: Array Traits
ordinaryTraits = [ weakTraits, usualTraits, strongTraits ]

-- | Weak: slow and sloppy, sees only the pair in hand and pops whatever it can.
weakTraits :: Traits
weakTraits = usualTraits { delay = 500.0, stepMs = 260.0, noise = 140.0, depth = 0, aim = 1 }

-- | Usual: careful but slow.
usualTraits :: Traits
usualTraits =
  { delay: 280.0, stepMs: 130.0, drop: pressDown, noise: 40.0, depth: 1, nextChain: 0.5, nextLinks: 0.5, nextLow: 0.5
  , aim: usualAim, links: 1.0, low: 1.0, danger: 8, tactics: 0
  }

-- | Strong: quick, drops at once and heeds the pairs ahead more.
strongTraits :: Traits
strongTraits = usualTraits { delay = quickPauseMs, stepMs = quickStepMs, drop = dropAtOnce, noise = 6.0, nextChain = 0.75, nextLinks = 0.75, nextLow = 0.75 }

-- | What the sliders offer for them.
traitRanges ::
  { delay :: Range, stepMs :: Range, drop :: Range, noise :: Range, depth :: Range, nextChain :: Range, nextLinks :: Range, nextLow :: Range
  , aim :: Range, links :: Range, low :: Range, danger :: Range, tactics :: Range
  }
traitRanges =
  { delay: { lo: 0.0, hi: 2000.0, step: 10.0 }
  , stepMs: { lo: 0.0, hi: 600.0, step: 5.0 }
  , drop: { lo: toNumber letFall, hi: toNumber dropAtOnce, step: 1.0 }
  , noise: { lo: 0.0, hi: 600.0, step: 2.0 }
  , depth: { lo: 0.0, hi: 3.0, step: 1.0 }
  , nextChain: { lo: 0.0, hi: 1.5, step: 0.05 }
  , nextLinks: { lo: 0.0, hi: 1.5, step: 0.05 }
  , nextLow: { lo: 0.0, hi: 1.5, step: 0.05 }
  , aim: { lo: 1.0, hi: toNumber maxMinChain, step: 1.0 }
  , links: { lo: 0.1, hi: 3.0, step: 0.1 }
  , low: { lo: 0.1, hi: 3.0, step: 0.1 }
  , danger: { lo: 3.0, hi: 12.0, step: 1.0 }
  , tactics: { lo: 0.0, hi: 1.0, step: 1.0 }
  }

-- | A CPU whose keys are blocked this many times gives up and just drops its pair.
maxTries :: Int
maxTries = 6

-- | A CPU waiting for its look-ahead holds still up to `lookAheadWaitMs`; when the answer
-- | comes it waits at most `answeredPauseMs` more.
lookAheadWaitMs :: Number
lookAheadWaitMs = 1200.0

answeredPauseMs :: Number
answeredPauseMs = 60.0

-- | The extra pause that the CPU-delay slider adds for every CPU (ms).
waitRange :: Range
waitRange = { lo: 0.0, hi: 1000.0, step: 1.0 }

-- | Announced garbage that makes a CPU holding chains back pop what it can unless chosen
-- | otherwise, and what the slider offers.
alarmAt :: Int
alarmAt = 1

alarmRange :: Range
alarmRange = { lo: 1.0, hi: 30.0, step: 1.0 }

-- ---- what a board is worth (the hand-made CPUs, and the neural CPU's `prior`) ----

-- | Two jellies of one colour side by side, and one on top of the other.
sideLinkWorth :: Int
sideLinkWorth = 10

stackLinkWorth :: Int
stackLinkWorth = 12

-- | Columns taller than `tallFrom` cost `tallPenalty` for each row above it. The spawn
-- | column and the one right of it are judged apart as well, as they matter most.
tallFrom :: Int
tallFrom = 7

tallPenalty :: Int
tallPenalty = 25

spawnTallFrom :: Int
spawnTallFrom = 6

spawnTallPenalty :: Int
spawnTallPenalty = 60

nextTallFrom :: Int
nextTallFrom = 8

nextTallPenalty :: Int
nextTallPenalty = 30

-- | A CPU that reads more than one pair ahead goes for longer chains: for every pair past
-- | the first it waits `deepAim` links longer before it pops, and it likes a board the more
-- | the longer the chain one more jelly could set off on it (that length squared, times
-- | `buildWorth`, times the pairs past the first).
deepAim :: Int
deepAim = 2

buildWorth :: Number
buildWorth = 40.0

-- | Reading more than one pair ahead takes too long for every place, so only the
-- | `lookRoots` best places after one pair are read further, and there only the `lookBeam`
-- | best places of each pair ahead are read on from.
lookRoots :: Int
lookRoots = 4

lookBeam :: Int
lookBeam = 2

-- | The worth of a placement that blocks the spawn point, which loses the game.
lostWorth :: Number
lostWorth = -1.0e6

-- | The points an ordinary clear earns: what the learning CPUs count as 1.
ordinaryClearPoints :: Number
ordinaryClearPoints = 320.0

-- ---- other ----

-- | Lower than any real rating: what a search for the best one starts from.
noRating :: Number
noRating = -1.0e9

-- | The music and effects volumes unless the player changes them, and what the sliders offer.
defaultVolume :: Number
defaultVolume = 0.6

defaultSfxVolume :: Number
defaultSfxVolume = 1.0

volumeRange :: Range
volumeRange = { lo: 0.0, hi: 1.0, step: 0.05 }

-- | Seeds for a game's random numbers are picked from 1 to this.
seedMax :: Int
seedMax = 2000000000
