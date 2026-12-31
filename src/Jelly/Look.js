// The values of this module: data/look.json. What each means is in Look.purs.
import look from "../../data/look.json" with { type: "json" };

export const {
  colours, faceColour, cheekColour, glossColour, heldRimColour, radiusShare, squashSwings,
  squashDepth, blinkEvery, blinkFor, blinkShift, eyeSpread, cheekSpread, jelly, rimShare, lightBand,
  darkFrom, darkBand, bodyShape, popLook, ghostScale, ghostAlpha,
  designCell, frameMs, levelCap, orbsPerLink, orbsMax, starsPerLink, doubleRingFrom, starsMax, curveFrom, starsFrom, wavesFrom, orbLook,
  waves, starLook, ringLook, orbGlow, starShape, ringLine, sparkCore, textMs, chainWord,
  dotColour, dotRadius, cross, previewLook, pageMaxWidth, pageMargin, stageMargin, reserved,
  headerHeight, widthPerHeight, minBoardHeight, manyBoards, manyBoardsDpr, dprRange, previewShare,
  hugeGarbage, largeGarbage, hugeIconsMax, narrowColumns, pictureMin, pictureMaxWidth,
  pictureMaxHeight, unitsAcross, unitMin, unitMax, tiles,
  resultDelayMs, replayEndMs, saidMs, bubbleGap,
  maxFrameMs, firstFrameMs, partsEveryMs, repaintDelayMs, pictureQuality, stampsMax,
  stampRoom
} = look;
