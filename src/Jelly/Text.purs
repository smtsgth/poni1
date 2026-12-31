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
import Jelly.Config (styleSteps, thinkBest, thinkLight)

-- ---- words with places to fill in ----

-- | Put the values in the places of a pattern that carry their names.
fill :: String -> Array (Tuple String String) -> String
fill pattern values = fromMaybe "" (head parts) <> joinWith "" (map place (drop 1 parts))
  where
  parts = split (Pattern "{") pattern
  place part = case Str.indexOf (Pattern "}") part of
    Just end | Just x <- lookup (Str.take end part) values -> x <> Str.drop (end + 1) part
    _ -> "{" <> part

-- | A value for the place of this name.
v :: String -> String -> Tuple String String
v = Tuple

-- | The same for a number.
num :: forall a. Show a => String -> a -> Tuple String String
num name = v name <<< show

-- | Every pattern, by the name of the function that fills it in.
foreign import patterns ::
  { cpu :: String
  , player :: String
  , boardCpu :: String
  , boardWasd :: String
  , boardArrows :: String
  , boardPad :: String
  , helpPad :: String
  , helpLine :: String
  , thinkCount :: String
  , styleChains :: String
  , rivalWeights :: String
  , rivalSlot :: String
  , rivalCount :: String
  , styleEnd :: String
  , chain :: String
  -- the end of a game
  , soloResult :: String
  , winner :: String
  , cpuWon :: String
  -- the music
  , songLoading :: String
  , songPlaying :: String
  , songChoice :: String
  -- the seats and their CPUs
  , weightsFor :: String
  , weightsOnCard :: String
  , ruleChoice :: String
  , cpuWithSet :: String
  , ruleNote :: String
  -- numbers with their units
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
  , gameCountCapped :: String
  , gamesAtOnce :: String
  , copyOf :: String
  , longestChainOf :: String
  , weightsDeleted :: String
  , weightsSent :: String
  , weightsReceived :: String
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

-- | Someone at the keys, in the menu of a seat and over their records.
foreign import human :: String

-- | The CPU strengths.
foreign import weakName :: String

-- | Level 1.
foreign import usualName :: String

-- | Level 2.
foreign import strongName :: String

-- | The neural network's CPU.
foreign import neuralName :: String

-- | The tactics CPU.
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

-- | For the person who plays with the left side of the keyboard.
boardWasd :: String -> String
boardWasd p = fill patterns.boardWasd [ v "p" p ]

-- | For the one who plays with the right side.
boardArrows :: String -> String
boardArrows p = fill patterns.boardArrows [ v "p" p ]

-- | For one who plays with controller `n` (from 1).
boardPad :: String -> Int -> String
boardPad p n = fill patterns.boardPad [ v "p" p, num "n" n ]

-- ---- the controls, on the setup screen ----

-- | The keys named here are set in `data/keys.json`: change them together.
foreign import helpWatch :: String

-- | When one person plays, who may use every key.
foreign import helpAlone :: String

-- | The left side of the keyboard.
foreign import helpWasd :: String

-- | The right side.
foreign import helpArrows :: String

-- | Controller `n` (from 1).
helpPad :: Int -> String
helpPad n = fill patterns.helpPad [ num "n" n ]

-- | One player's controls, and several players' on one line.
helpLine :: String -> String -> String
helpLine p keys = fill patterns.helpLine [ v "p" p, v "keys" keys ]

-- | The lines of all players who are people, one after another.
helpLines :: Array String -> String
helpLines = joinWith helpBreak

-- | What stands between them.
foreign import helpBreak :: String

-- ---- during and after a game ----

-- | On the button of the side panel while a game runs.
foreign import pause :: String

-- | On the same button while it is paused.
foreign import resume :: String

-- | Over the board when a chain of `n` pops.
chain :: Int -> String
chain n = fill patterns.chain [ num "n" n ]

-- | Over a board of a match that is out.
foreign import lost :: String

-- | Over the board that has won.
foreign import won :: String

-- | The result's title when a game alone is over.
foreign import gameOver :: String

-- | The result of playing alone: points and longest chain.
soloResult :: Int -> Int -> String
soloResult points best = fill patterns.soloResult [ num "points" points, num "best" best ]

-- | The result's title when a person has won.
winner :: String -> String
winner name = fill patterns.winner [ v "name" name ]

-- | Below it.
foreign import congratulations :: String

-- | The result's title when a CPU has won.
cpuWon :: String -> String
cpuWon name = fill patterns.cpuWon [ v "name" name ]

-- | Each player's longest chain, after the winner.
longestChains :: Array { player :: String, chain :: Int } -> String
longestChains xs = fill patterns.longestChains [ v "chains" (joinWith longestChainsBreak (map one xs)) ]
  where
  one x = fill patterns.longestChain [ v "player" x.player, num "chain" x.chain ]

-- | What stands between the players there.
foreign import longestChainsBreak :: String

-- | The result's title when nobody is left.
foreign import draw :: String

-- ---- music and backgrounds ----

-- | While a song's instruments are fetched.
songLoading :: String -> String
songLoading name = fill patterns.songLoading [ v "name" name ]

-- | While it plays.
songPlaying :: String -> String
songPlaying name = fill patterns.songPlaying [ v "name" name ]

-- | When they could not be fetched.
foreign import bgmFailed :: String

-- | When no music is chosen.
foreign import bgmOff :: String

-- | Choices in the menus of the side panel.
foreign import allSongs :: String

-- | The `n`th song in the list, with its length.
songChoice :: Int -> String -> String -> String
songChoice n name time = fill patterns.songChoice [ num "n" n, v "name" name, v "time" time ]

-- | The choice of no music.
foreign import noMusic :: String

-- | The choice of another board pattern with each game.
foreign import randomBackground :: String

-- ---- the setup screen ----

-- | The menu of a neural CPU's weights at a seat, and its first choice: the ones on the card.
weightsFor :: String -> String
weightsFor p = fill patterns.weightsFor [ v "p" p ]

-- | That first choice, with the name and games of the weights now on the card.
weightsOnCard :: String -> Int -> String
weightsOnCard name games = fill patterns.weightsOnCard [ v "name" name, num "games" games ]

-- | In the seat menus, where the kept sets of settings will be; and a CPU's name with one.
foreign import noSets :: String

-- | A CPU's strength together with the name of a set.
cpuWithSet :: String -> String -> String
cpuWithSet name set = fill patterns.cpuWithSet [ v "name" name, v "set" set ]

-- | Under the seats, while the neural CPUs are set to play the teacher's way.
foreign import weightsUnused :: String

-- | Beside the slider when 連鎖縛り is off.
foreign import noRule :: String

-- | Beside the slider: the shortest chain that sends garbage.
ruleChoice :: Int -> String
ruleChoice n = fill patterns.ruleChoice [ num "n" n ]

-- | Under the slider with one player: it is a rule for matches.
foreign import ruleAlone :: String

-- | Under the slider otherwise: what the rule does.
ruleNote :: Int -> String
ruleNote n = fill patterns.ruleNote [ num "n" n ]

-- | Values beside their sliders: times, a share and a number of garbage jellies.
seconds :: Number -> String
seconds n = fill patterns.seconds [ num "n" n ]

-- | Thousandths of a second.
millis :: Int -> String
millis n = fill patterns.millis [ num "n" n ]

-- | A share, in hundredths.
percent :: Int -> String
percent n = fill patterns.percent [ num "n" n ]

-- | From this many garbage jellies on.
alarmFrom :: Int -> String
alarmFrom n = fill patterns.alarmFrom [ num "n" n ]

-- ---- the ordinary CPUs' card ----

-- | What can be set about them: the name of each setting, and what it does (in a bubble).
type Words = { name :: String, hint :: String }

-- | Those words for each setting, named as in `Config.Traits`.
foreign import traits ::
  { delay :: Words, stepMs :: Words, drop :: Words, noise :: Words, depth :: Words
  , nextChain :: Words, nextLinks :: Words, nextLow :: Words
  , aim :: Words, links :: Words, low :: Words, danger :: Words, tactics :: Words
  }

-- | The button that explains a slider, and what is read out for it.
foreign import helpMark :: String

-- | What a screen reader says for that button.
explain :: Words -> String
explain w = fill patterns.explain [ v "name" w.name, v "hint" w.hint ]

-- | What a set of the ordinary CPUs' settings is called until it is given a name.
cpuSlotName :: Int -> String
cpuSlotName n = fill patterns.cpuSlotName [ num "n" n ]

-- | The buttons that switch a setting on or off altogether.
foreign import onName :: String

-- | On the other button.
foreign import offName :: String

-- | Whether a CPU decides with the tactics' eyes.
tacticsStyle :: Int -> String
tacticsStyle n = if n > 0 then tacticsOn else tacticsOff

-- | It does.
foreign import tacticsOn :: String

-- | It goes by the settings of the card.
foreign import tacticsOff :: String

-- | How a CPU lets its pair down: by itself, with the down key held, or at once.
dropStyle :: Int -> String
dropStyle n = fromMaybe "" (dropStyles !! n)

-- | The words for that, in the order of `Traits.drop` (`Jelly.Config`).
foreign import dropStyles :: Array String

-- | The shortest chain a CPU goes for.
aimAt :: Int -> String
aimAt n = if n <= 1 then aimAny else ruleChoice n

-- | When it pops whatever it can.
foreign import aimAny :: String

-- | A height of the middle column.
rowsHigh :: Int -> String
rowsHigh n = fill patterns.rowsHigh [ num "n" n ]

-- | The button that undoes what was set for a strength.
resetCpu :: String -> String
resetCpu name = fill patterns.resetCpu [ v "name" name ]

-- ---- the neural CPU's card ----

-- | How many games the weights on the card have learned from.
learnedGames :: Int -> String
learnedGames n = fill patterns.learnedGames [ num "n" n ]

-- | The button that turns learning while playing on and off (`fixed`: the built-in weights).
learnButton :: { fixed :: Boolean, learn :: Boolean } -> String
learnButton b = if b.fixed then learnFixed else if b.learn then learnOn else learnOff

-- | The built-in weights never learn.
foreign import learnFixed :: String

-- | Playing teaches the weights.
foreign import learnOn :: String

-- | Playing leaves them as they are.
foreign import learnOff :: String

-- | A set of weights in the list, with its games.
slotChoice :: String -> Int -> String
slotChoice name games = fill patterns.slotChoice [ v "name" name, num "games" games ]

-- | Beside the slider for the number of practice games.
gameCount :: Int -> String
gameCount n = fill patterns.gameCount [ num "n" n ]

-- | The same for a number above what imitating the teacher plays.
gameCountCapped :: { n :: Int, max :: Int } -> String
gameCountCapped { n, max } = fill patterns.gameCountCapped [ num "n" n, num "max" max ]

-- | How many practice games run side by side, and how many suit this machine.
gamesAtOnce :: { usual :: Int, n :: Int } -> String
gamesAtOnce x = fill patterns.gamesAtOnce [ num "n" x.n, num "usual" x.usual ]

-- | Names of weights; they are saved with the weights.
foreign import builtinWeights :: String

-- | Weights that began knowing nothing; the number is added.
foreign import newWeights :: String

-- | Weights that lessons from the teacher have made.
foreign import imitationWeights :: String

-- | A copy of other weights.
copyOf :: String -> String
copyOf name = fill patterns.copyOf [ v "name" name ]

-- | The weights kept from a practice because they made the longest chains.
longestChainOf :: String -> String
longestChainOf name = fill patterns.longestChainOf [ v "name" name ]

-- | Messages under the card.
foreign import practiceStopped :: String

-- | After the weights were made to forget.
foreign import learningReset :: String

-- | After weights were deleted.
foreign import deleted :: String

-- | The name of the file in the gist that devices share weights through.
foreign import gistFile :: String

-- | The files for the records and the settings.
foreign import gistRecords :: String

-- | The settings' one.
foreign import gistSettings :: String

-- | After settings were received.
foreign import settingsReceived :: String

-- | Sending and receiving one set of weights.
foreign import noOwnWeights :: String

-- | The buttons under the list of weights.
foreign import weightsSend :: String

-- | For those in the gist.
foreign import weightsReceive :: String

-- | Nothing has been sent yet.
foreign import noSharedWeights :: String

-- | For deleting them there.
foreign import weightsDelete :: String

-- | Before the second press.
foreign import deleteSure :: String

-- | After deleting so many.
weightsDeleted :: Int -> String
weightsDeleted n = fill patterns.weightsDeleted [ num "n" n ]

-- | When none is pressed.
foreign import pickWeights :: String

-- | After sending so many.
weightsSent :: Int -> String
weightsSent n = fill patterns.weightsSent [ num "n" n ]

-- | After receiving them.
weightsReceived :: Int -> String
weightsReceived n = fill patterns.weightsReceived [ num "n" n ]

-- | What the bar under the neural tab is about.
foreign import weightsBar :: String

-- | The button that clears the records, and what it says before the second press.
foreign import clearRecords :: String

-- | The second time.
foreign import clearSure :: String

-- | Sharing: under way, and what can go wrong.
foreign import syncing :: String

-- | No token has been typed in.
foreign import syncNoToken :: String

-- | GitHub did not accept it.
foreign import syncBadToken :: String

-- | GitHub cannot be reached (from the claude.ai page, never).
foreign import syncOffline :: String

-- | Anything else.
foreign import syncFailed :: String

-- | After the weights of this name were saved to a file.
savedFile :: String -> String
savedFile name = fill patterns.savedFile [ v "name" name ]

-- | The name of the file that keeps all the weights (its ending is added).
foreign import backupName :: String

-- | After all of them were.
foreign import savedAll :: String

-- | When a file has none that can be read.
foreign import noWeightsInFile :: String

-- | How many were read from a file.
loadedWeights :: Int -> String
loadedWeights n = fill patterns.loadedWeights [ num "n" n ]

-- ---- practice and imitation ----

-- | Progress after `k` of `total` games, with the points of the last one.
practicing :: Int -> Int -> Array Int -> String
practicing k total points = fill patterns.practicing
  [ num "done" k, num "total" total, v "points" (joinWith practicePointsBreak (map show points)) ]

-- | What stands between those points.
foreign import practicePointsBreak :: String

-- | When practice on the page had to end because a game started.
foreign import practiceInterrupted :: String

-- | After all the games.
practiceDone :: Int -> String
practiceDone total = fill patterns.practiceDone [ num "total" total ]

-- | Before the first game of the teacher is over.
imitationStart :: Int -> String
imitationStart total = fill patterns.imitationStart [ num "total" total ]

-- | Progress after a game of the teacher: boards collected in it, how far the network was
-- | from the teacher's values, boards kept, and seconds left.
imitating :: { done :: Int, total :: Int, boards :: Int, gap :: Number, kept :: Int, left :: Int } -> String
imitating p = fill patterns.imitating
  [ num "done" p.done, num "total" p.total, num "boards" p.boards
  , num "gap" p.gap, num "kept" p.kept, num "left" p.left
  ]

-- | After the last one.
imitationDone :: Int -> String
imitationDone total = fill patterns.imitationDone [ num "total" total ]

-- | When the browser allows no workers: the teacher's games would stop the page.
foreign import needsWorker :: String

-- | When a worker breaks down during the lessons.
foreign import workerStopped :: String

-- ---- records ----

-- | The measures the best games are ranked by (`Jelly.Records.categories`): points,
foreign import recordScore :: String

-- | the longest chain,
foreign import recordChain :: String

-- | the garbage sent in all,
foreign import recordSent :: String

-- | the garbage sent with one pair,
foreign import recordBig :: String

-- | the most groups popped at once,
foreign import recordGroups :: String

-- | the jellies popped,
foreign import recordPopped :: String

-- | and how often the board was emptied.
foreign import recordClears :: String

-- | Points.
pointsScored :: Int -> String
pointsScored n = fill patterns.pointsScored [ num "n" n ]

-- | The length of a chain.
chains :: Int -> String
chains n = fill patterns.chains [ num "n" n ]

-- | A number of jellies.
pieces :: Int -> String
pieces n = fill patterns.pieces [ num "n" n ]

-- | A number of groups.
groupsAtOnce :: Int -> String
groupsAtOnce n = fill patterns.groupsAtOnce [ num "n" n ]

-- | How often.
times :: Int -> String
times n = fill patterns.times [ num "n" n ]

-- | Before a person has played a game.
foreign import noRecords :: String

-- | Before a CPU has.
foreign import noCpuRecords :: String

-- | For a measure in which no game so far has anything.
foreign import noneOfKind :: String

-- | The CPUs together, as the button for their records.
foreign import cpus :: String

-- | On the button that shows a game again.
foreign import watch :: String

-- | How a game went for the player: alone, won, lost or drawn.
match :: forall r. { players :: Int, result :: Int | r } -> String
match m
  | m.players <= 1 = matchAlone
  | m.result > 0 = fill patterns.matchWon [ num "players" m.players ]
  | m.result < 0 = fill patterns.matchLost [ num "players" m.players ]
  | otherwise = fill patterns.matchDrawn [ num "players" m.players ]

-- | There was one player.
foreign import matchAlone :: String

-- | What all games of people, or of CPUs, come to.
totals :: forall r. { games :: Int, wins :: Int, losses :: Int, popped :: Int, sent :: Int, clears :: Int, secs :: Int | r } -> String
totals t = fill patterns.totals
  [ num "games" t.games, num "wins" t.wins, num "losses" t.losses
  , num "popped" t.popped, num "sent" t.sent, num "clears" t.clears, num "minutes" (t.secs / 60)
  ]

-- | How many chains of each length there were.
chainTotals :: Array { length :: String, count :: Int } -> String
chainTotals cs = fill patterns.chainTotals [ v "counts" (joinWith chainTotalsBreak (map one cs)) ]
  where
  one c = fill patterns.chainTotal [ v "length" c.length, num "count" c.count ]

-- | What stands between them.
foreign import chainTotalsBreak :: String

-- | The last length counted, which has the longer chains with it.
orLonger :: Int -> String
orLonger n = fill patterns.orLonger [ num "n" n ]

-- | On the buttons for the speed of a replay.
replaySpeed :: Int -> String
replaySpeed n = fill patterns.replaySpeed [ num "n" n ]

-- | Over the boards when a replay has ended.
foreign import replayEnd :: String

-- | On the button when the replay is no longer kept.
foreign import noReplay :: String

-- | The choices for how far ahead to read, from none.
foreign import depths :: Array String

-- | On the button that saves the settings to the chosen set.
foreign import save :: String

-- | For a moment after it was pressed.
foreign import saved :: String

-- | On the button that calls the set up.
foreign import load :: String

-- | For a moment after it was pressed.
foreign import loaded :: String

-- | The name of the file with everything in it.
foreign import backupAll :: String

-- | After it was saved.
foreign import backupSaved :: String

-- | The button that restores, and what it says before the second press.
foreign import restore :: String

-- | The second time.
foreign import restoreSure :: String

-- | After restoring.
foreign import restored :: String

-- | When the file is no such backup.
foreign import notBackup :: String

-- | How hard the neural and tactics CPUs think, by the setting: the named ones, and the count
-- | of placements read ahead between them.
thinkName :: Int -> String
thinkName n
  | n == thinkLight = fromMaybe "" (thinkNames !! 0)
  | n == thinkBest = fromMaybe "" (thinkNames !! 1)
  | otherwise = fill patterns.thinkCount [ num "n" n ]

-- | Those words.
foreign import thinkNames :: Array String

-- | What the tactics CPU plays for, `0` (to win) to `styleSteps` (long chains).
styleName :: Int -> String
styleName n =
  if n <= 0 then ended 0
  else if n >= styleSteps then ended 1
  else fill patterns.styleChains [ num "n" share ]
  where
  share = n * 100 / styleSteps
  ended i = fill patterns.styleEnd [ num "n" share, v "word" (fromMaybe "" (styleNames !! i)) ]

-- | The words at the two ends.
foreign import styleNames :: Array String

-- | The explanations of the two sliders.
foreign import thinkWords :: Words

-- | That of the style.
foreign import styleWords :: Words

-- | After settings and records were sent by hand.
foreign import sentAll :: String

-- | When there are no settings to receive.
foreign import noSharedSettings :: String

-- | Why nothing can be received just now.
foreign import notNow :: String

-- | A rival of practice that is the learner itself.
foreign import rivalItself :: String

-- | A rival that plays with stored weights.
rivalWeights :: String -> String
rivalWeights name = fill patterns.rivalWeights [ v "name" name ]

-- | A rival drawn at random.
foreign import rivalRandom :: String

-- | The name of the nth slot of rivals.
rivalSlot :: Int -> String
rivalSlot n = fill patterns.rivalSlot [ num "n" n ]

-- | How many slots are in use.
rivalCount :: Int -> String
rivalCount n = fill patterns.rivalCount [ num "n" n ]
