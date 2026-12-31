-- | The ids of the elements in `src/page.html` that the code looks up. Import qualified
-- | (`import Jelly.Ids as Id`): an id changed in the page is changed here and nowhere else.
module Jelly.Ids where

import Prelude

-- ---- the boards and what covers them ----

-- | Holds the boards; `Jelly.View` fills it.
boards :: String
boards = "boards"

-- | Covers the boards while no game runs: the setup screen or a result is in it.
overlay :: String
overlay = "ov"

-- | The setup screen.
setupBox :: String
setupBox = "setup"

-- | The result of a game.
resultBox :: String
resultBox = "result"

-- | Its big words: who has won.
resultTitle :: String
resultTitle = "rt"

-- | The line below: points or longest chains.
resultText :: String
resultText = "rp"

-- | Covers the boards while a game is paused.
pauseOverlay :: String
pauseOverlay = "pov"

-- ---- the setup screen ----

-- | The buttons for the number of players.
playersButton :: Int -> String
playersButton n = "np" <> show n

-- | Holds a row with the menus for each player.
seats :: String
seats = "slots"

-- | The menu of who sits at a board.
seatMenu :: Int -> String
seatMenu i = "seat" <> show i

-- | The menu of weights for the neural CPU at a seat.
seatWeights :: Int -> String
seatWeights i = "weights" <> show i

-- | Says when the chosen weights are not used.
weightsNote :: String
weightsNote = "weightsnote"

-- | Says which keys the players have.
controlsLine :: String
controlsLine = "ctl"

-- | The slider for 連鎖縛り.
minChain :: String
minChain = "minchain"

-- | What that slider stands at.
minChainLabel :: String
minChainLabel = "minchainv"

-- | What that means for the game.
minChainNote :: String
minChainNote = "minchainnote"

-- | Starts a game.
start :: String
start = "go"

-- | Starts another one from the result.
again :: String
again = "again"

-- | Goes from the result to the setup screen.
back :: String
back = "back"

-- ---- the side panel ----

-- | The longest chain so far, playing alone.
bestChain :: String
bestChain = "mc"

-- | The high score, playing alone.
highScore :: String
highScore = "hs"

-- | Pauses the game, or lets it go on.
pause :: String
pause = "pz"

-- | The pause screen's button to go on.
resume :: String
resume = "resume"

-- | Leaves the game, or a replay.
menu :: String
menu = "menu"

-- | Dots on the board.
gridOn :: String
gridOn = "gon"

-- | No dots.
gridOff :: String
gridOff = "goff"

-- | CPUs pause before they move.
quickOn :: String
quickOn = "qon"

-- | CPUs move at once.
quickOff :: String
quickOff = "qoff"

-- | The tabs of the settings (from 0; the first is the match), the settings as a whole and
-- | the places on the setup and pause screens that take them.
tabButton :: Int -> String
tabButton k = "tab" <> show k

-- | What a tab shows.
tabPanel :: Int -> String
tabPanel k = "panel" <> show k

-- | All the settings, which move between the two screens (`View.placeSettings`).
settings :: String
settings = "settings"

-- | The pause screen's way back to the setup screen.
quit :: String
quit = "quit"

-- | Their place on the setup screen.
setupSlot :: String
setupSlot = "setupslot"

-- | Their place on the pause screen.
pauseSlot :: String
pauseSlot = "pauseslot"

-- | The records' tab: whose, its kinds, its list and totals; and the speed of a replay.
recordWho :: String
recordWho = "recwho"

-- | Holds a button for each measure.
recordKinds :: String
recordKinds = "reccats"

-- | The list of the best games.
recordList :: String
recordList = "reclist"

-- | What all games come to.
recordTotals :: String
recordTotals = "rectotals"

-- | Shown in the side panel during a replay.
speedBox :: String
speedBox = "speed"

-- | Holds the buttons in it.
speedButtons :: String
speedButtons = "speeds"

-- | How hard the CPUs think, its value beside it.
thinkSlider :: String
thinkSlider = "think"

-- | Where that value is written.
thinkLabel :: String
thinkLabel = "thinkv"

-- | What the tactics CPU plays for, the same.
styleSlider :: String
styleSlider = "tactic"

-- | Where its value is written.
styleLabel :: String
styleLabel = "tacticv"

-- | How long cleared jellies take to vanish.
popSlider :: String
popSlider = "popms"

-- | What that slider stands at (so with every "Label" here).
popLabel :: String
popLabel = "popv"

-- | How long settling jellies take to fall a row.
fallSlider :: String
fallSlider = "dropms"

-- | Its value.
fallLabel :: String
fallLabel = "dropv"

-- | The extra pause of CPUs.
waitSlider :: String
waitSlider = "cpuwait"

-- | Its value.
waitLabel :: String
waitLabel = "waitv"

-- | From how much announced garbage a CPU that holds chains back pops.
alarmSlider :: String
alarmSlider = "alarm"

-- | Its value.
alarmLabel :: String
alarmLabel = "alarmv"

-- | The song that is playing.
nowPlaying :: String
nowPlaying = "now"

-- | The menu of songs.
bgm :: String
bgm = "bgm"

-- | The slider for the music.
volume :: String
volume = "vol"

-- | The slider for the sound effects.
sfxVolume :: String
sfxVolume = "sfxvol"

-- | The menu of the page's pictures.
pageBackground :: String
pageBackground = "pagebg"

-- | The menu of the boards' patterns.
boardBackground :: String
boardBackground = "bgsel"

-- ---- the touch buttons ----

-- | Moves the pair left, again and again while held.
touchLeft :: String
touchLeft = "bl"

-- | Moves it right.
touchRight :: String
touchRight = "br"

-- | Lets it fall faster while held.
touchDown :: String
touchDown = "bd"

-- | Turns it left.
touchTurnLeft :: String
touchTurnLeft = "bz"

-- | Turns it right.
touchTurnRight :: String
touchTurnRight = "bx"

-- ---- the ordinary CPUs' card ----

-- | The buttons for which strength the card shows.
cpuButton :: Int -> String
cpuButton level = "cpu" <> show level

-- | The buttons for the kept sets of settings, and the name of the one in use.
cpuSlots :: String
cpuSlots = "cpuslots"

-- | Where the chosen set is given its name.
cpuSlotName :: String
cpuSlotName = "cpuslotname"

-- | Saves the settings in use to the chosen set.
cpuSave :: String
cpuSave = "cpusave"

-- | Calls the chosen set up.
cpuLoad :: String
cpuLoad = "cpuload"

-- | Holds the settings of the strength that is shown.
cpuKnobs :: String
cpuKnobs = "cpuknobs"

-- | The bubble that explains a setting.
bubble :: String
bubble = "bubble"

-- | Puts that strength back as it was at first.
cpuReset :: String
cpuReset = "cpureset"

-- ---- the neural CPU's card ----

-- | How many games the weights have learned from.
nnStat :: String
nnStat = "nnstat"

-- | The menu of saved weights.
nnSlot :: String
nnSlot = "nnslot"

-- | The name of those in use.
nnName :: String
nnName = "nnname"

-- | Makes new weights that know nothing.
nnNew :: String
nnNew = "nnnew"

-- | Copies those in use.
nnCopy :: String
nnCopy = "nncopy"

-- | Deletes those in use.
nnDelete :: String
nnDelete = "nndel"

-- | The row for files, hidden while practice runs.
nnFiles :: String
nnFiles = "nnfiles"

-- | Files are to be safetensors in 64-bit numbers.
nnSafetensors64 :: String
nnSafetensors64 = "nnsafe64"

-- | Files are to be JSON.
nnJson :: String
nnJson = "nnjson"

-- | Files are to be safetensors.
nnSafetensors :: String
nnSafetensors = "nnsafe"

-- | Saves the weights in use to a file.
nnSave :: String
nnSave = "nnsave"

-- | Saves all of them to one file.
nnSaveAll :: String
nnSaveAll = "nnsaveall"

-- | Reads weights from a file.
nnLoad :: String
nnLoad = "nnload"

-- | The row with the number of practice games.
nnCount :: String
nnCount = "nncount"

-- | That number.
nnCountLabel :: String
nnCountLabel = "nnnum"

-- | Its slider.
nnCountSlider :: String
nnCountSlider = "nnrange"

-- | The row with how many of them run side by side.
nnAtOnce :: String
nnAtOnce = "nnatonce"

-- | That number.
nnAtOnceLabel :: String
nnAtOnceLabel = "nnatoncev"

-- | Its slider.
nnAtOnceSlider :: String
nnAtOnceSlider = "nnatoncer"

-- | Switches learning while playing on or off.
nnLearn :: String
nnLearn = "nnlearn"

-- | Holds the buttons for how many CPUs play each practice game.
nnPracticeSizes :: String
nnPracticeSizes = "nnplayers"

-- | The buttons for how many CPUs play each practice game.
nnPracticeSize :: Int -> String
nnPracticeSize k = "nnp" <> show k

-- | Starts practice against itself.
nnTrain :: String
nnTrain = "nntrain"

-- | Starts lessons from the teacher.
nnImitate :: String
nnImitate = "nnimit"

-- | Stops either of them.
nnStop :: String
nnStop = "nnstop"

-- | Makes the weights in use forget what they have learned.
nnReset :: String
nnReset = "nnreset"

-- | How far practice is, and other messages of the card.
nnProgress :: String
nnProgress = "nnprog"

-- | The same in the side panel, shown while practice runs.
nnLive :: String
nnLive = "nnlive"

-- | The message there.
nnLiveText :: String
nnLiveText = "nnlivetxt"

-- | The button there that stops practice.
nnLiveStop :: String
nnLiveStop = "nnstop2"

-- | The bar under the tabs for sharing between devices, and what it is about to share.
shareBar :: String
shareBar = "sharebar"

-- | The words that say it.
shareWhat :: String
shareWhat = "sharewhat"

-- | The GitHub token typed in.
shareToken :: String
shareToken = "sharetoken"

-- | Send the settings.
shareSend :: String
shareSend = "sharesend"

-- | Receive the settings.
shareReceive :: String
shareReceive = "sharereceive"

-- | How it went.
shareMessage :: String
shareMessage = "sharemsg"

-- | The menu of the weights in the gist.
sharePick :: String
sharePick = "sharepick"

-- | Deletes weights from the gist.
shareDelete :: String
shareDelete = "sharedelete"

-- | Saves everything to a file.
backupSave :: String
backupSave = "backupsave"

-- | Puts it back.
backupLoad :: String
backupLoad = "backupload"

-- | Clears the records.
recordClear :: String
recordClear = "recclear"

-- | The row with the token and the buttons for settings and records.
syncRow :: String
syncRow = "syncrow"

-- | Sends settings and records.
syncSend :: String
syncSend = "syncsend"

-- | Receives them.
syncReceive :: String
syncReceive = "syncreceive"

-- | The names of those two sliders, where their "?" goes.
thinkTitle :: String
thinkTitle = "thinktitle"

-- | That of the style.
styleTitle :: String
styleTitle = "tactictitle"

-- | The row with the buttons that save and restore everything.
backupRow :: String
backupRow = "backup"

-- | The button for the strongest way of thinking.
thinkBestButton :: String
thinkBestButton = "thinkbest"

-- | The buttons beside it: no looking ahead, and looking ahead.
thinkNoneButton :: String
thinkNoneButton = "thinknone"

thinkAheadButton :: String
thinkAheadButton = "thinkahead"

-- | The menus of the rivals of practice, from 1, their rows and the box of them all.
rivalMenu :: Int -> String
rivalMenu i = "rival" <> show i

rivalBox :: Int -> String
rivalBox i = "rivalbox" <> show i

nnRivals :: String
nnRivals = "nnrivals"

-- | The slider for the number of those slots, its figure and its row.
nnRivalCountSlider :: String
nnRivalCountSlider = "nnrivalr"

nnRivalCountLabel :: String
nnRivalCountLabel = "nnrivalv"

nnRivalSlots :: String
nnRivalSlots = "nnrivalcount"
