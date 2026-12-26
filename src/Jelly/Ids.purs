-- | The ids of the elements in `src/page.html` that the code looks up. Import qualified
-- | (`import Jelly.Ids as Id`): an id changed in the page is changed here and nowhere else.
module Jelly.Ids where

import Prelude

-- ---- the boards and what covers them ----

boards :: String
boards = "boards"

overlay :: String
overlay = "ov"

setupBox :: String
setupBox = "setup"

resultBox :: String
resultBox = "result"

resultTitle :: String
resultTitle = "rt"

resultText :: String
resultText = "rp"

pauseOverlay :: String
pauseOverlay = "pov"

-- ---- the setup screen ----

-- | The buttons for the number of players.
playersButton :: Int -> String
playersButton n = "np" <> show n

seats :: String
seats = "slots"

-- | The menu of who sits at a board.
seatMenu :: Int -> String
seatMenu i = "seat" <> show i

-- | The menu of weights for the neural CPU at a seat.
seatWeights :: Int -> String
seatWeights i = "weights" <> show i

weightsNote :: String
weightsNote = "weightsnote"

controlsLine :: String
controlsLine = "ctl"

minChain :: String
minChain = "minchain"

minChainLabel :: String
minChainLabel = "minchainv"

minChainNote :: String
minChainNote = "minchainnote"

start :: String
start = "go"

again :: String
again = "again"

back :: String
back = "back"

-- ---- the side panel ----

bestChain :: String
bestChain = "mc"

highScore :: String
highScore = "hs"

pause :: String
pause = "pz"

resume :: String
resume = "resume"

menu :: String
menu = "menu"

gridOn :: String
gridOn = "gon"

gridOff :: String
gridOff = "goff"

quickOn :: String
quickOn = "qon"

quickOff :: String
quickOff = "qoff"

-- | The tabs of the settings (from 0; the first is the match), the settings as a whole and
-- | the places on the setup and pause screens that take them.
tabButton :: Int -> String
tabButton k = "tab" <> show k

tabPanel :: Int -> String
tabPanel k = "panel" <> show k

settings :: String
settings = "settings"

-- | The pause screen's way back to the setup screen.
quit :: String
quit = "quit"

setupSlot :: String
setupSlot = "setupslot"

pauseSlot :: String
pauseSlot = "pauseslot"

-- | The records' tab: whose, its kinds, its list and totals; and the speed of a replay.
recordWho :: String
recordWho = "recwho"

recordKinds :: String
recordKinds = "reccats"

recordList :: String
recordList = "reclist"

recordTotals :: String
recordTotals = "rectotals"

speedBox :: String
speedBox = "speed"

speedButtons :: String
speedButtons = "speeds"

-- | The buttons for what the tactics CPU goes for.
chainsOn :: String
chainsOn = "tcon"

chainsOff :: String
chainsOff = "tcoff"

-- | The buttons for how hard the neural CPU thinks.
thinkButton :: Int -> String
thinkButton k = "th" <> show k

popSlider :: String
popSlider = "popms"

popLabel :: String
popLabel = "popv"

fallSlider :: String
fallSlider = "dropms"

fallLabel :: String
fallLabel = "dropv"

waitSlider :: String
waitSlider = "cpuwait"

waitLabel :: String
waitLabel = "waitv"

alarmSlider :: String
alarmSlider = "alarm"

alarmLabel :: String
alarmLabel = "alarmv"

nowPlaying :: String
nowPlaying = "now"

bgm :: String
bgm = "bgm"

volume :: String
volume = "vol"

sfxVolume :: String
sfxVolume = "sfxvol"

pageBackground :: String
pageBackground = "pagebg"

boardBackground :: String
boardBackground = "bgsel"

-- ---- the touch buttons ----

touchLeft :: String
touchLeft = "bl"

touchRight :: String
touchRight = "br"

touchDown :: String
touchDown = "bd"

touchTurnLeft :: String
touchTurnLeft = "bz"

touchTurnRight :: String
touchTurnRight = "bx"

-- ---- the ordinary CPUs' card ----

-- | The buttons for which strength the card shows.
cpuButton :: Int -> String
cpuButton level = "cpu" <> show level

-- | The buttons for the kept sets of settings, and the name of the one in use.
cpuSlots :: String
cpuSlots = "cpuslots"

cpuSlotName :: String
cpuSlotName = "cpuslotname"

cpuSave :: String
cpuSave = "cpusave"

cpuLoad :: String
cpuLoad = "cpuload"

cpuKnobs :: String
cpuKnobs = "cpuknobs"

-- | The bubble that explains a setting.
bubble :: String
bubble = "bubble"

cpuReset :: String
cpuReset = "cpureset"

-- ---- the neural CPU's card ----

nnStat :: String
nnStat = "nnstat"

nnSlot :: String
nnSlot = "nnslot"

nnName :: String
nnName = "nnname"

nnNew :: String
nnNew = "nnnew"

nnCopy :: String
nnCopy = "nncopy"

nnDelete :: String
nnDelete = "nndel"

nnFiles :: String
nnFiles = "nnfiles"

nnJson :: String
nnJson = "nnjson"

nnSafetensors :: String
nnSafetensors = "nnsafe"

nnSave :: String
nnSave = "nnsave"

nnSaveAll :: String
nnSaveAll = "nnsaveall"

nnLoad :: String
nnLoad = "nnload"

nnCount :: String
nnCount = "nncount"

nnCountLabel :: String
nnCountLabel = "nnnum"

nnCountSlider :: String
nnCountSlider = "nnrange"

nnAtOnce :: String
nnAtOnce = "nnatonce"

nnAtOnceLabel :: String
nnAtOnceLabel = "nnatoncev"

nnAtOnceSlider :: String
nnAtOnceSlider = "nnatoncer"

nnLearn :: String
nnLearn = "nnlearn"

nnPracticeSizes :: String
nnPracticeSizes = "nnplayers"

-- | The buttons for how many CPUs play each practice game.
nnPracticeSize :: Int -> String
nnPracticeSize k = "nnp" <> show k

nnTrain :: String
nnTrain = "nntrain"

nnImitate :: String
nnImitate = "nnimit"

nnStop :: String
nnStop = "nnstop"

nnReset :: String
nnReset = "nnreset"

nnProgress :: String
nnProgress = "nnprog"

nnLive :: String
nnLive = "nnlive"

nnLiveText :: String
nnLiveText = "nnlivetxt"

nnLiveStop :: String
nnLiveStop = "nnstop2"
