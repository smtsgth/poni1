-- | The words the game shows. The words themselves are in `data/text.json`: change the
-- | wording there. Those with places to fill in, such as "{n}連鎖以上", are its `patterns`; the
-- | functions here fill them in, and a pattern may use its places in any order. Not there are
-- | the fixed words of the page (`data/page.json`) and the names of the songs
-- | (`data/songs.json`), of the board patterns (`data/look.json`) and of the page's pictures
-- | (`data/paintings.json`).
module Jelly.Text where

import Prelude

import Data.Array (drop, head, (!!))
import Data.Foldable (lookup)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, split)
import Data.String as Str
import Data.Tuple (Tuple(..))

-- ---- words with places to fill in ----

-- | Put the values in the places of a pattern that carry their names.
fill :: String -> Array (Tuple String String) -> String
fill pattern values = fromMaybe "" (head parts) <> joinWith "" (map place (drop 1 parts))
  where
  parts = split (Pattern "{") pattern
  place part = case Str.indexOf (Pattern "}") part of
    Just end | Just x <- lookup (Str.take end part) values -> x <> Str.drop (end + 1) part
    _ -> "{" <> part

v :: String -> String -> Tuple String String
v = Tuple

num :: forall a. Show a => String -> a -> Tuple String String
num name = v name <<< show

foreign import patterns ::
  { cpu :: String
  , player :: String
  , boardCpu :: String
  , boardWasd :: String
  , boardArrows :: String
  , boardPad :: String
  , helpPad :: String
  , helpLine :: String
  , chain :: String
  , soloResult :: String
  , winner :: String
  , cpuWon :: String
  , songLoading :: String
  , songPlaying :: String
  , songChoice :: String
  , weightsFor :: String
  , weightsOnCard :: String
  , ruleChoice :: String
  , cpuWithSet :: String
  , ruleNote :: String
  , seconds :: String
  , millis :: String
  , percent :: String
  , alarmFrom :: String
  , explain :: String
  , cpuSlotName :: String
  , rowsHigh :: String
  , resetCpu :: String
  , learnedGames :: String
  , slotChoice :: String
  , gameCount :: String
  , gamesAtOnce :: String
  , copyOf :: String
  , longestChainOf :: String
  , savedFile :: String
  , loadedWeights :: String
  , practiceDone :: String
  , imitationStart :: String
  , imitationDone :: String
  , imitating :: String
  , pointsScored :: String
  , chains :: String
  , pieces :: String
  , groupsAtOnce :: String
  , times :: String
  , orLonger :: String
  , replaySpeed :: String
  , totals :: String
  , longestChains :: String
  , longestChain :: String
  , practicing :: String
  , matchWon :: String
  , matchLost :: String
  , matchDrawn :: String
  , chainTotals :: String
  , chainTotal :: String
  }

-- ---- players and their boards ----

foreign import human :: String

-- | The CPU strengths.
foreign import weakName :: String

foreign import usualName :: String

foreign import strongName :: String

foreign import neuralName :: String

foreign import tacticName :: String

-- | A CPU of some strength.
cpu :: String -> String
cpu name = fill patterns.cpu [ v "name" name ]

-- | The short name of the `n`th player (from 1).
player :: Int -> String
player n = fill patterns.player [ num "n" n ]

-- | Above the board of a person alone.
foreign import score :: String

-- | Above a board when there are more players: who plays it, and with which keys.
boardCpu :: String -> String -> String
boardCpu p name = fill patterns.boardCpu [ v "p" p, v "name" name ]

boardWasd :: String -> String
boardWasd p = fill patterns.boardWasd [ v "p" p ]

boardArrows :: String -> String
boardArrows p = fill patterns.boardArrows [ v "p" p ]

boardPad :: String -> Int -> String
boardPad p n = fill patterns.boardPad [ v "p" p, num "n" n ]

-- ---- the controls, on the setup screen ----

-- | The keys named here are set in `data/keys.json`: change them together.
foreign import helpWatch :: String

foreign import helpAlone :: String

foreign import helpWasd :: String

foreign import helpArrows :: String

helpPad :: Int -> String
helpPad n = fill patterns.helpPad [ num "n" n ]

-- | One player's controls, and several players' on one line.
helpLine :: String -> String -> String
helpLine p keys = fill patterns.helpLine [ v "p" p, v "keys" keys ]

helpLines :: Array String -> String
helpLines = joinWith helpBreak

foreign import helpBreak :: String

-- ---- during and after a game ----

foreign import pause :: String

foreign import resume :: String

-- | Over the board when a chain of `n` pops.
chain :: Int -> String
chain n = fill patterns.chain [ num "n" n ]

foreign import lost :: String

foreign import won :: String

foreign import gameOver :: String

-- | The result of playing alone: points and longest chain.
soloResult :: Int -> Int -> String
soloResult points best = fill patterns.soloResult [ num "points" points, num "best" best ]

winner :: String -> String
winner name = fill patterns.winner [ v "name" name ]

foreign import congratulations :: String

cpuWon :: String -> String
cpuWon name = fill patterns.cpuWon [ v "name" name ]

-- | Each player's longest chain, after the winner.
longestChains :: Array { player :: String, chain :: Int } -> String
longestChains xs = fill patterns.longestChains [ v "chains" (joinWith longestChainsBreak (map one xs)) ]
  where
  one x = fill patterns.longestChain [ v "player" x.player, num "chain" x.chain ]

foreign import longestChainsBreak :: String

foreign import draw :: String

-- ---- music and backgrounds ----

songLoading :: String -> String
songLoading name = fill patterns.songLoading [ v "name" name ]

songPlaying :: String -> String
songPlaying name = fill patterns.songPlaying [ v "name" name ]

foreign import bgmFailed :: String

foreign import bgmOff :: String

-- | Choices in the menus of the side panel.
foreign import allSongs :: String

-- | The `n`th song in the list, with its length.
songChoice :: Int -> String -> String -> String
songChoice n name time = fill patterns.songChoice [ num "n" n, v "name" name, v "time" time ]

foreign import noMusic :: String

foreign import randomBackground :: String

-- ---- the setup screen ----

-- | The menu of a neural CPU's weights at a seat, and its first choice: the ones on the card.
weightsFor :: String -> String
weightsFor p = fill patterns.weightsFor [ v "p" p ]

weightsOnCard :: String -> Int -> String
weightsOnCard name games = fill patterns.weightsOnCard [ v "name" name, num "games" games ]

-- | In the seat menus, where the kept sets of settings will be; and a CPU's name with one.
foreign import noSets :: String

cpuWithSet :: String -> String -> String
cpuWithSet name set = fill patterns.cpuWithSet [ v "name" name, v "set" set ]

-- | Under the seats, while the neural CPUs are set to play the teacher's way.
foreign import weightsUnused :: String

foreign import noRule :: String

ruleChoice :: Int -> String
ruleChoice n = fill patterns.ruleChoice [ num "n" n ]

foreign import ruleAlone :: String

ruleNote :: Int -> String
ruleNote n = fill patterns.ruleNote [ num "n" n ]

-- | Values beside their sliders: times, a share and a number of garbage jellies.
seconds :: Number -> String
seconds n = fill patterns.seconds [ num "n" n ]

millis :: Int -> String
millis n = fill patterns.millis [ num "n" n ]

percent :: Int -> String
percent n = fill patterns.percent [ num "n" n ]

alarmFrom :: Int -> String
alarmFrom n = fill patterns.alarmFrom [ num "n" n ]

-- ---- the ordinary CPUs' card ----

-- | What can be set about them: the name of each setting, and what it does (in a bubble).
type Words = { name :: String, hint :: String }

foreign import traits ::
  { delay :: Words, stepMs :: Words, drop :: Words, noise :: Words, depth :: Words
  , nextChain :: Words, nextLinks :: Words, nextLow :: Words
  , aim :: Words, links :: Words, low :: Words, danger :: Words, tactics :: Words
  }

-- | The button that explains a slider, and what is read out for it.
foreign import helpMark :: String

explain :: Words -> String
explain w = fill patterns.explain [ v "name" w.name, v "hint" w.hint ]

-- | What a set of the ordinary CPUs' settings is called until it is given a name.
cpuSlotName :: Int -> String
cpuSlotName n = fill patterns.cpuSlotName [ num "n" n ]

-- | The buttons that switch a setting on or off altogether.
foreign import onName :: String

foreign import offName :: String

-- | Whether a CPU decides with the tactics' eyes.
tacticsStyle :: Int -> String
tacticsStyle n = if n > 0 then tacticsOn else tacticsOff

foreign import tacticsOn :: String

foreign import tacticsOff :: String

-- | How a CPU lets its pair down: by itself, with the down key held, or at once.
dropStyle :: Int -> String
dropStyle n = fromMaybe "" (dropStyles !! n)

foreign import dropStyles :: Array String

aimAt :: Int -> String
aimAt n = if n <= 1 then aimAny else ruleChoice n

foreign import aimAny :: String

rowsHigh :: Int -> String
rowsHigh n = fill patterns.rowsHigh [ num "n" n ]

-- | The button that undoes what was set for a strength.
resetCpu :: String -> String
resetCpu name = fill patterns.resetCpu [ v "name" name ]

-- ---- the neural CPU's card ----

learnedGames :: Int -> String
learnedGames n = fill patterns.learnedGames [ num "n" n ]

-- | The button that turns learning while playing on and off (`fixed`: the built-in weights).
learnButton :: { fixed :: Boolean, learn :: Boolean } -> String
learnButton b = if b.fixed then learnFixed else if b.learn then learnOn else learnOff

foreign import learnFixed :: String

foreign import learnOn :: String

foreign import learnOff :: String

-- | A set of weights in the list, with its games.
slotChoice :: String -> Int -> String
slotChoice name games = fill patterns.slotChoice [ v "name" name, num "games" games ]

gameCount :: Int -> String
gameCount n = fill patterns.gameCount [ num "n" n ]

-- | How many practice games run side by side, and how many suit this machine.
gamesAtOnce :: { usual :: Int, n :: Int } -> String
gamesAtOnce x = fill patterns.gamesAtOnce [ num "n" x.n, num "usual" x.usual ]

-- | Names of weights; they are saved with the weights.
foreign import builtinWeights :: String

foreign import newWeights :: String

foreign import imitationWeights :: String

copyOf :: String -> String
copyOf name = fill patterns.copyOf [ v "name" name ]

longestChainOf :: String -> String
longestChainOf name = fill patterns.longestChainOf [ v "name" name ]

-- | Messages under the card.
foreign import practiceStopped :: String

foreign import learningReset :: String

foreign import deleted :: String

savedFile :: String -> String
savedFile name = fill patterns.savedFile [ v "name" name ]

foreign import savedAll :: String

foreign import noWeightsInFile :: String

loadedWeights :: Int -> String
loadedWeights n = fill patterns.loadedWeights [ num "n" n ]

-- ---- practice and imitation ----

practicing :: Int -> Int -> Array Int -> String
practicing k total points = fill patterns.practicing
  [ num "done" k, num "total" total, v "points" (joinWith practicePointsBreak (map show points)) ]

foreign import practicePointsBreak :: String

foreign import practiceInterrupted :: String

practiceDone :: Int -> String
practiceDone total = fill patterns.practiceDone [ num "total" total ]

imitationStart :: Int -> String
imitationStart total = fill patterns.imitationStart [ num "total" total ]

-- | Progress after a game of the teacher: boards collected in it, how far the network was
-- | from the teacher's values, boards kept, and seconds left.
imitating :: { done :: Int, total :: Int, boards :: Int, gap :: Number, kept :: Int, left :: Int } -> String
imitating p = fill patterns.imitating
  [ num "done" p.done, num "total" p.total, num "boards" p.boards
  , num "gap" p.gap, num "kept" p.kept, num "left" p.left
  ]

imitationDone :: Int -> String
imitationDone total = fill patterns.imitationDone [ num "total" total ]

foreign import needsWorker :: String

foreign import workerStopped :: String

-- ---- records ----

foreign import recordScore :: String

foreign import recordChain :: String

foreign import recordSent :: String

foreign import recordBig :: String

foreign import recordGroups :: String

foreign import recordPopped :: String

foreign import recordClears :: String

pointsScored :: Int -> String
pointsScored n = fill patterns.pointsScored [ num "n" n ]

chains :: Int -> String
chains n = fill patterns.chains [ num "n" n ]

pieces :: Int -> String
pieces n = fill patterns.pieces [ num "n" n ]

groupsAtOnce :: Int -> String
groupsAtOnce n = fill patterns.groupsAtOnce [ num "n" n ]

times :: Int -> String
times n = fill patterns.times [ num "n" n ]

foreign import noRecords :: String

foreign import noCpuRecords :: String

-- | For a measure in which no game so far has anything.
foreign import noneOfKind :: String

-- | The CPUs together, as the button for their records.
foreign import cpus :: String

foreign import watch :: String

-- | How a game went for the player: alone, won, lost or drawn.
match :: forall r. { players :: Int, result :: Int | r } -> String
match m
  | m.players <= 1 = matchAlone
  | m.result > 0 = fill patterns.matchWon [ num "players" m.players ]
  | m.result < 0 = fill patterns.matchLost [ num "players" m.players ]
  | otherwise = fill patterns.matchDrawn [ num "players" m.players ]

foreign import matchAlone :: String

totals :: forall r. { games :: Int, wins :: Int, losses :: Int, popped :: Int, sent :: Int, clears :: Int, secs :: Int | r } -> String
totals t = fill patterns.totals
  [ num "games" t.games, num "wins" t.wins, num "losses" t.losses
  , num "popped" t.popped, num "sent" t.sent, num "clears" t.clears, num "minutes" (t.secs / 60)
  ]

chainTotals :: Array { length :: String, count :: Int } -> String
chainTotals cs = fill patterns.chainTotals [ v "counts" (joinWith chainTotalsBreak (map one cs)) ]
  where
  one c = fill patterns.chainTotal [ v "length" c.length, num "count" c.count ]

foreign import chainTotalsBreak :: String

orLonger :: Int -> String
orLonger n = fill patterns.orLonger [ num "n" n ]

replaySpeed :: Int -> String
replaySpeed n = fill patterns.replaySpeed [ num "n" n ]

foreign import replayEnd :: String

foreign import noReplay :: String

-- | The choices for how far ahead to read, from none.
foreign import depths :: Array String

foreign import save :: String

foreign import saved :: String

foreign import load :: String

foreign import loaded :: String
