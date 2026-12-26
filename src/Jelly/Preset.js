// The weights. What each value means is in Preset.purs.
import data from "../../data/weights.json" with { type: "json" };

export const { games, weights, chainsNet, winsNet, tacticWeights } = data;
