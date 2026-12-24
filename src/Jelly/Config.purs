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

-- | How long cleared jellies take to vanish unless the player changes it, and the most
-- | the slider allows.
popMs :: Number
popMs = 520.0

popMsMax :: Number
popMsMax = 1000.0

-- | How long settling jellies take to fall one row unless the player changes it, and the
-- | most the slider allows.
fallMs :: Number
fallMs = 150.0

fallMsMax :: Number
fallMsMax = 300.0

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

-- ---- CPUs ----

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

-- | How hard the neural CPU thinks: no look-ahead, a little, more, or the teacher's way.
thinkLight :: Int
thinkLight = 0

thinkUsual :: Int
thinkUsual = 1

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

-- | How each CPU strength plays: randomness added to its judgement (`noise`), the pause
-- | before it starts moving and the time between its key presses (ms), and whether it
-- | drops the pair at once.
type Traits = { noise :: Number, delay :: Number, stepMs :: Number, hardDrop :: Boolean }

-- | Weak: sloppy and slow.
weakTraits :: Traits
weakTraits = { noise: 140.0, delay: 500.0, stepMs: 260.0, hardDrop: false }

-- | Usual: careful but slow.
usualTraits :: Traits
usualTraits = { noise: 40.0, delay: 280.0, stepMs: 130.0, hardDrop: false }

-- | Strong, and also the teacher: quick, and drops at once.
strongTraits :: Traits
strongTraits = { noise: 6.0, delay: quickPauseMs, stepMs: quickStepMs, hardDrop: true }

-- | Neural: as quick as strong, with no randomness.
neuralTraits :: Traits
neuralTraits = { noise: 0.0, delay: quickPauseMs, stepMs: quickStepMs, hardDrop: true }

-- | A CPU whose keys are blocked this many times gives up and just drops its pair.
maxTries :: Int
maxTries = 6

-- | A CPU waiting for its look-ahead holds still up to `lookAheadWaitMs`; when the answer
-- | comes it waits at most `answeredPauseMs` more.
lookAheadWaitMs :: Number
lookAheadWaitMs = 1200.0

answeredPauseMs :: Number
answeredPauseMs = 60.0

-- | The longest extra pause the CPU-delay slider adds.
waitMaxMs :: Number
waitMaxMs = 1000.0

-- | Announced garbage that makes a CPU holding chains back pop what it can unless chosen
-- | otherwise, and the most the slider offers.
alarmAt :: Int
alarmAt = 1

alarmMin :: Int
alarmMin = 1

alarmMax :: Int
alarmMax = 30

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

-- | The music and effects volumes (0 to 1) unless the player changes them.
defaultVolume :: Number
defaultVolume = 0.6

defaultSfxVolume :: Number
defaultSfxVolume = 1.0

-- | Seeds for a game's random numbers are picked from 1 to this.
seedMax :: Int
seedMax = 2000000000
