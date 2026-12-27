-- | The neural CPU's weights that come with the app (brain number 0, `Jelly.Brains`). They were
-- | grown from the values a one-pair search finds: the teacher (in `Jelly.AI`) rates every
-- | placement, and for the best placement of the next pair the network itself is asked about the
-- | board left, and a fresh network learns all of those answers. In games of 120 seconds they
-- | average a longest chain of about 6 with the strong thinking setting (about 5.2 without
-- | looking ahead). The text is the base64 form of a safetensors file (`Jelly.Net.toBase64`).
-- | All of it is in `data/weights.json`.
module Jelly.Preset (games, weights, tacticsForChains, tacticsForWins, tacticWeights) where

import FFI.Loops (floats)

-- | The games of learning shown for them.
foreign import games :: Int

-- | The weights, as base64 of a safetensors file.
foreign import weights :: String

-- | The two networks of the tactics CPU (`Jelly.Tactics.netRate`): their numbers as 32-bit
-- | floats in base64. Both learnt from who won games against itself, against earlier stages of
-- | itself and against the other CPUs. The one for chains then learnt again with chains of four
-- | links and more counting beside the win: it builds longer ones and wins a little less.
tacticsForChains :: Array Number
tacticsForChains = floats chainsNet

-- | The one that only goes for the win.
tacticsForWins :: Array Number
tacticsForWins = floats winsNet

-- | The text of the first of them.
foreign import chainsNet :: String

-- | The text of the second.
foreign import winsNet :: String

-- | The plain weights of 戦術の目, one for each of the numbers that describe a place, found by
-- | trying changes to them and keeping what won more games. Those that are the same for
-- | every place are left at 0.
foreign import tacticWeights :: Array Number
