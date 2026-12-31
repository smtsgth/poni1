// The values of this module: data/rules.json, data/cpu.json, data/scales.json. What each means is in Config.purs.
import rules from "../../data/rules.json" with { type: "json" };
import cpu from "../../data/cpu.json" with { type: "json" };
import scales from "../../data/scales.json" with { type: "json" };

export const {
  groupSize, pointsPerJelly, chainBonus, chainBonusMax, groupBonusMax, colourBonus,
  colourBonusMax, hardDropPoints, softDropPoints, pointsPerGarbage, garbageDropMax, garbageJitter,
  maxMinChain, maxPlayers, popMs, popRange, fallMs, fallRange, fallAccel, squashMs, pairStartMs,
  pairLevelStepMs, pairMinMs, softDropMs, levelEveryMs, levelEveryPoints, maxSpeedLevel, lockMs,
  softLockMs, lockResets, rankingSize, syncEveryMs, syncRetryMs, replayMoveShare, replayBudget, replaySpeeds, chainCounts,
  defaultVolume, defaultSfxVolume, volumeRange
} = rules;

export const {
  cpuSlots, cpuSlotNameMax, tacticDeepMax, tacticMix, tacticOrdinaryLooks, tacticNoiseScale,
  quickPauseMs, usualAim, weakTraits, usualTraits, strongTraits, traitRanges,
  maxTries, lookAheadWaitMs, answeredPauseMs, waitRange, alarmAt, alarmRange, sideLinkWorth,
  stackLinkWorth, tallFrom, tallPenalty, spawnTallFrom, spawnTallPenalty, nextTallFrom,
  nextTallPenalty, deepAim, buildWorth, lookRoots, lookBeam, ordinaryClearPoints, chainWorth,
  clearedWorth, popInDangerWorth, shortPopCost, dangerChainWorth, spreadPenalty, keepLowPenalty, dangerSpare,
  classicBoardShare, longChain, shortChainCost, tallDanger, seedWeight, waysWeight,
  teacherNextShare, teacherBeam, deepDepth, deepWidth, deepRating, deepChain, deepFade, deepWaste, deepWaitMs, usualLooks, teacherMix, boardShare, nextShare,
  hiddenUnits, discount, rewardMax, deathReward, learningExplore, learnRate, battleLimitMs,
  replayedSteps, memoryMax, straying, valueLimit, practiceExplore, practiceRate, trialEvery,
  imitatePasses, imitateRate, keptSamples, reuseEvery, teacherMs, threeBonus, unevenPenalty,
  priorScale, priorMin, priorMax, maxPresses, counterPointWeight, weightSpread, errorLimit,
  trialGames, trialPlayers, maxWorkers, rivalSlotsMax, gamesRange, gamesPerTen, gamesStart, practiceSizeMin,
  imitateGamesMax, brainNameMax,
  practiceStepMs, sliceMs, ticksPerCheck,
  popFrames, fallFrames, rainOrder, noWayOutCost,
  netSeed, battlePairs, boardSeedStep, replayStride, replayOffset, trialSeed, trialSeedStep
} = cpu;

export const { tacticUnits, neuralScales, tacticScales } = scales;
