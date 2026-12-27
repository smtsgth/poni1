// The songs and how they are composed: data/songs.json. What each value means is in Songs.purs.
import music from "../../data/songs.json" with { type: "json" };

export const {
  songs, form, ending, modulateFrom, lowestDegree, highestDegree, firstDegrees, leaps, steps,
  lastDegrees, scales
} = music;
