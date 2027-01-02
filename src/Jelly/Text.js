// The values of this module: data/text.json. What each means is in Text.purs.
import text from "../../data/text.json" with { type: "json" };

export const {
  human, weakName, usualName, strongName, neuralName, tacticName, score, helpWatch, helpAlone,
  helpWasd, helpArrows, helpBreak, pause, resume, lost, won, gameOver, congratulations,
  longestChainsBreak, draw, bgmFailed, bgmOff, allSongs, noMusic, randomBackground, weightsUnused,
  noRule, noSets, ruleAlone, traits, helpMark, onName, offName, tacticsOn, tacticsOff, dropStyles, aimAny,
  learnFixed, learnOn, learnOff, builtinWeights, newWeights, imitationWeights, practiceStopped,
  learningReset, deleted, unreadableBrain, backupName, gistFile, gistRecords, gistSettings, settingsReceived, noOwnWeights, weightsSend, weightsReceive, weightsDelete, deleteSure, noSharedWeights, pickWeights, weightsBar, rivalItself, rivalRandom, sentAll, noSharedSettings, notNow, styleNames, thinkWords, styleWords, backupAll, backupSaved, restore, restoreSure, restored, notBackup, clearRecords, clearSure, syncing, syncNoToken, syncBadToken, syncOffline, syncFailed, savedAll, noWeightsInFile, practicePointsBreak, practiceInterrupted,
  needsWorker, workerStopped, recordScore, recordChain, recordSent, recordBig, recordGroups,
  recordPopped, recordClears, noRecords, noCpuRecords, noneOfKind, cpus, watch, matchAlone, chainTotalsBreak, replayEnd, noReplay,
  depths, save, saved, load, loaded, patterns
} = text;
