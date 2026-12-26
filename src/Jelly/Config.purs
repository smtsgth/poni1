-- | The numbers that decide how the game plays: scoring and garbage, falling and
-- | locking, the CPUs' timing and their rules of thumb, and the limits of the choices in
-- | the menus. This module says what each value means; the values themselves are data, in
-- | `data/rules.json` (the game) and `data/cpu.json` (the CPUs): change them there and every
-- | part of the game that uses them follows. The board's own shape is in `Jelly.Core`.
-- |
-- | The values under "what a board is worth" are also what the neural CPU's network was
-- | trained on top of, so changing them weakens trained weights.
module Jelly.Config where

import Prelude

-- | What a slider offers: the least, the most and the step between.
type Range = { lo :: Number, hi :: Number, step :: Number }

-- ---- popping and scoring ----

-- | How many jellies of one colour must touch to pop.
foreign import groupSize :: Int

-- | Points for each popped jelly, before the bonuses multiply them.
foreign import pointsPerJelly :: Int

-- | The bonus for each chain number, from the first link on: 0, then 8, 16, 32, rising
-- | by 32 a link. Chains longer than the table get `chainBonusMax`.
foreign import chainBonus :: Array Int

foreign import chainBonusMax :: Int

-- | A group bigger than `groupSize` adds its size less `groupSize - 1` to the bonus
-- | (2 for five, 3 for six, ...), up to this.
foreign import groupBonusMax :: Int

-- | The bonus for the number of colours popped at once (0 to 5 of them).
foreign import colourBonus :: Array Int

foreign import colourBonusMax :: Int

-- | Points for each row of a hard drop, and of falling with the down key held.
foreign import hardDropPoints :: Int

foreign import softDropPoints :: Int

-- ---- garbage and matches ----

-- | Points that send one garbage jelly.
foreign import pointsPerGarbage :: Int

-- | At most this much garbage falls on a board at once.
foreign import garbageDropMax :: Int

-- | Garbage falls from above the board, each jelly from up to this many rows higher.
foreign import garbageJitter :: Number

-- | 連鎖縛り off (every chain sends garbage), and the strictest one offered (the teacher
-- | CPU builds chains this long).
noMinChain :: Int
noMinChain = 1

foreign import maxMinChain :: Int

foreign import maxPlayers :: Int

-- ---- falling and locking (times in ms) ----

-- | How long cleared jellies take to vanish unless the player changes it, and what the
-- | slider offers.
foreign import popMs :: Number

foreign import popRange :: Range

-- | How long settling jellies take to fall one row unless the player changes it, and what the
-- | slider offers.
foreign import fallMs :: Number

foreign import fallRange :: Range

-- | How fast settling jellies speed up (rows per ms, per ms, at the usual `fallMs`).
foreign import fallAccel :: Number

-- | How long the squash after landing takes to fade.
foreign import squashMs :: Number

-- | The falling pair takes `pairStartMs` a row at first and `pairLevelStepMs` less at
-- | each level, at best `pairMinMs`; `softDropMs` while the down key is held.
foreign import pairStartMs :: Number

foreign import pairLevelStepMs :: Number

foreign import pairMinMs :: Number

foreign import softDropMs :: Number

-- | The level goes up with time in a match and with points when playing alone.
foreign import levelEveryMs :: Number

foreign import levelEveryPoints :: Int

foreign import maxSpeedLevel :: Int

-- | A resting pair locks after this long (less with the down key held). Moving or turning
-- | it starts the wait again, up to `lockResets` times.
foreign import lockMs :: Number

foreign import softLockMs :: Number

foreign import lockResets :: Int

-- ---- records ----

-- | How many games each ranking keeps.
foreign import rankingSize :: Int

-- | In a replay, the share of a pair's time spent going across before it comes down.
foreign import replayMoveShare :: Number

-- | How many characters of replays are kept at most (the browser's storage is small, and
-- | the neural CPU's weights live there too).
foreign import replayBudget :: Int

-- | How many times faster a replay can be run.
foreign import replaySpeeds :: Array Int

-- | Chains are counted by length up to this; longer ones count with it.
foreign import chainCounts :: Int

-- ---- CPUs ----

-- | How many sets of settings for the ordinary CPUs can be kept, and the longest name of one.
foreign import cpuSlots :: Int

foreign import cpuSlotNameMax :: Int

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
foreign import tacticLooks :: Array Int

-- | How much the looking ahead counts in the tactics' rating.
foreign import tacticMix :: Number

-- | The ordinary CPUs with 戦術の目: how many places they look into with the next pair (if
-- | they look at it at all), and what their noise is divided by (the tactics' ratings are
-- | much smaller numbers than those of their rules of thumb).
foreign import tacticOrdinaryLooks :: Int

foreign import tacticNoiseScale :: Number

-- | How hard the neural CPU thinks: no look-ahead, a little, more, or the teacher's way.
thinkLight :: Int
thinkLight = 0

thinkStrong :: Int
thinkStrong = 2

thinkBest :: Int
thinkBest = 3

-- | The neural CPU and the teacher pause this long before moving a pair (ms).
foreign import quickPauseMs :: Number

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
foreign import usualAim :: Int

-- | The hand-made CPUs, in the order of their levels.
ordinaryTraits :: Array Traits
ordinaryTraits = [ weakTraits, usualTraits, strongTraits ]

-- | Weak: slow and sloppy, sees only the pair in hand and pops whatever it can.
foreign import weakTraits :: Traits

-- | Usual: careful but slow.
foreign import usualTraits :: Traits

-- | Strong: quick, drops at once and heeds the pairs ahead more.
foreign import strongTraits :: Traits

-- | What the sliders offer for them.
foreign import traitRanges ::
  { delay :: Range, stepMs :: Range, drop :: Range, noise :: Range, depth :: Range, nextChain :: Range, nextLinks :: Range, nextLow :: Range
  , aim :: Range, links :: Range, low :: Range, danger :: Range, tactics :: Range
  }

-- | A CPU whose keys are blocked this many times gives up and just drops its pair.
foreign import maxTries :: Int

-- | The tactics count on this many key presses for one pair at most (a pair boxed in can turn
-- | back and forth for ever).
foreign import maxPresses :: Int

-- | A CPU waiting for its look-ahead holds still up to `lookAheadWaitMs`; when the answer
-- | comes it waits at most `answeredPauseMs` more.
foreign import lookAheadWaitMs :: Number

foreign import answeredPauseMs :: Number

-- | The extra pause that the CPU-delay slider adds for every CPU (ms).
foreign import waitRange :: Range

-- | Announced garbage that makes a CPU holding chains back pop what it can unless chosen
-- | otherwise, and what the slider offers.
foreign import alarmAt :: Int

foreign import alarmRange :: Range

-- ---- what a board is worth (the hand-made CPUs, and the neural CPU's `prior`) ----

-- | Two jellies of one colour side by side, and one on top of the other.
foreign import sideLinkWorth :: Int

foreign import stackLinkWorth :: Int

-- | What the neural CPU's `prior` (`Jelly.Sim`) likes and dislikes besides: a group of three, the
-- | seed of a chain (boards that keep several of them, rather than popping each at once, set up
-- | long chains), and each row of difference between neighbouring columns. The sum is divided by
-- | `priorScale` and kept between `priorMin` and `priorMax`. The networks learnt to correct
-- | what comes out, so changing these spoils trained weights.
foreign import threeBonus :: Number

foreign import unevenPenalty :: Number

foreign import priorScale :: Number

foreign import priorMin :: Number

foreign import priorMax :: Number

-- | Columns taller than `tallFrom` cost `tallPenalty` for each row above it. The spawn
-- | column and the one right of it are judged apart as well, as they matter most.
foreign import tallFrom :: Int

foreign import tallPenalty :: Int

foreign import spawnTallFrom :: Int

foreign import spawnTallPenalty :: Int

foreign import nextTallFrom :: Int

foreign import nextTallPenalty :: Int

-- | A CPU that reads more than one pair ahead goes for longer chains: for every pair past
-- | the first it waits `deepAim` links longer before it pops, and it likes a board the more
-- | the longer the chain one more jelly could set off on it (that length squared, times
-- | `buildWorth`, times the pairs past the first).
foreign import deepAim :: Int

foreign import buildWorth :: Number

-- | Reading more than one pair ahead takes too long for every place, so only the
-- | `lookRoots` best places after one pair are read further, and there only the `lookBeam`
-- | best places of each pair ahead are read on from.
foreign import lookRoots :: Int

foreign import lookBeam :: Int

-- | When garbage is announced, a cleared point counts as many jellies left on the board
-- | (`Jelly.AI.counter`).
foreign import counterPointWeight :: Int

-- | The worth of a placement that blocks the spawn point, which loses the game.
lostWorth :: Number
lostWorth = -1.0e6

-- | The points an ordinary clear earns: what the learning CPUs count as 1.
foreign import ordinaryClearPoints :: Number

-- ---- how the hand-made CPUs and the teacher judge a placement (`Jelly.AI`) ----

-- | A chain worth going for scores its length squared times this, plus `clearedWorth`
-- | for each jelly it clears.
foreign import chainWorth :: Int

foreign import clearedWorth :: Int

-- | A shorter pop is worth this in danger (or to a CPU that pops whatever it can), and costs
-- | otherwise.
foreign import popInDangerWorth :: Number

foreign import shortPopCost :: Number

-- | In danger, each link of a chain is worth this too.
foreign import dangerChainWorth :: Int

-- | Costs each row between the tallest and the shortest column.
foreign import spreadPenalty :: Int

-- | How much the board a placement leaves counts beside the best the next pair could do
-- | from it (when the CPU reads ahead).
foreign import classicBoardShare :: Number

-- | A pop counts as worth doing only from a chain of this many (or when in danger);
-- | smaller early pops are penalised by `shortChainCost` per missing link, so the teacher
-- | waits and builds. 6 gave chains of about 6, 8 gives about 7 in 120-second games.
foreign import longChain :: Int

foreign import shortChainCost :: Number

-- | The tallest column counts as dangerous above this share of the visible rows.
foreign import tallDanger :: Number

-- | Reward (x feature 24) for a board where one more jelly could start a long chain.
foreign import seedWeight :: Number

-- | Reward (x feature 25) for the number of ways such a chain could be started.
foreign import waysWeight :: Number

-- | How much the best the next pair could do counts, against the rating of the board itself.
foreign import teacherNextShare :: Number

-- | How many of the best-rated placements are also looked into with the next pair
-- | (the rest are not worth the time).
foreign import teacherBeam :: Int

-- | How many of its best placements the neural CPU looks into with the next pair, for the
-- | usual and the strong setting of its thinking.
foreign import usualLooks :: Int

foreign import strongLooks :: Int

-- | How much the teacher's rating of a placement (`teacherRate`) counts, added
-- | to the network's own, when the CPU looks a pair ahead and is set to think hard.
foreign import teacherMix :: Number

-- | Looking ahead, a board's worth and the best board the next pair could make from it
-- | share the future between them.
foreign import boardShare :: Number

foreign import nextShare :: Number

-- ---- the neural CPU's learning (`Jelly.AI`, `Jelly.Train`, `Jelly.Practice`) ----

-- | The size of the network: its hidden units.
foreign import hiddenUnits :: Int

-- | How much the future counts for compared with points now.
foreign import discount :: Number

-- | A pop's reward grows with its points up to this.
foreign import rewardMax :: Number

-- | What running out of room is worth.
foreign import deathReward :: Number

-- | How often a CPU that is still learning tries a random placement.
foreign import learningExplore :: Number

-- | Size of each learning step.
foreign import learnRate :: Number

-- | The width of the range (centred on 0) that a new network's weights start in, and the most
-- | that one step of training takes the error to be.
foreign import weightSpread :: Number

foreign import errorLimit :: Number

-- | A battle is called off after this much game time.
foreign import battleLimitMs :: Number

-- | How many remembered steps are learned again with each new one.
foreign import replayedSteps :: Int

-- | How many recent steps are remembered for replay.
foreign import memoryMax :: Int

-- | How often the network, playing for examples, strays onto a random placement.
foreign import straying :: Number

-- | The teacher's worths are kept within this of zero, the range they normally have (a board
-- | from which every next placement loses would be worth about -600000 and wreck the fit).
foreign import valueLimit :: Number

-- | Exploration (chance of a random placement) and step size while practising.
foreign import practiceExplore :: Number

foreign import practiceRate :: Number

-- | A trial of the network runs after every this many practice games.
foreign import trialEvery :: Int

-- | A trial is this many fixed games, each between `trialPlayers` CPUs.
foreign import trialGames :: Int

foreign import trialPlayers :: Int

-- | At most this many practice workers run at once (fewer when the machine has fewer processors).
foreign import maxWorkers :: Int

-- | The slider for the number of practice games has `gamesPerTen` steps to each power of ten (so
-- | position 0 is 1 game) and starts at `gamesStart`; `gamesRange` is how far it runs.
foreign import gamesRange :: Range

foreign import gamesPerTen :: Number

foreign import gamesStart :: Int

-- | How many CPUs play each practice game: the fewest (and first choice).
foreign import practiceSizeMin :: Int

-- | Imitation is capped at this many games, because a game takes long.
foreign import imitateGamesMax :: Int

-- | Names of weights are kept to this many characters.
foreign import brainNameMax :: Int

-- | How hard each game of imitation teaches: passes over its boards and step size.
foreign import imitatePasses :: Int

foreign import imitateRate :: Number

-- | How many of the latest boards (with the teacher's worth of each) are kept to teach from
-- | again; every `reuseEvery`th of them is, with each game.
foreign import keptSamples :: Int

foreign import reuseEvery :: Int

-- | How long the teachers play in each game of imitation (ms of game time).
foreign import teacherMs :: Number

-- ---- other ----

-- | Lower than any real rating: what a search for the best one starts from.
noRating :: Number
noRating = -1.0e9

-- | The music and effects volumes unless the player changes them, and what the sliders offer.
foreign import defaultVolume :: Number

foreign import defaultSfxVolume :: Number

foreign import volumeRange :: Range

-- | Seeds for a game's random numbers are picked from 1 to this.
seedMax :: Int
seedMax = 2000000000
