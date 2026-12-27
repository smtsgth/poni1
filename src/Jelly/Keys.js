// The values of this module: data/keys.json. What each means is in Keys.purs.
import keys from "../../data/keys.json" with { type: "json" };

export const {
  wasdKeys, arrowKeys, loneKeys, pauseKeys, startKey, padControls, stickAxis, stickThreshold,
  padsMax, repeatDelayMs, repeatMs, wheelStep,
  wheelLine
} = keys;
