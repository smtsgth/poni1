-- | The words the game shows: change the wording here. Not here are the fixed words of the
-- | page (in `index.html`) and the names of the songs (`Jelly.Songs`) and of the
-- | backgrounds (`Jelly.Backgrounds`, `Jelly.Paintings`), which stay beside their data.
module Jelly.Text where

import Prelude

import Data.String (joinWith)

-- ---- players and their boards ----

human :: String
human = "にんげん"

-- | The CPU strengths.
weakName :: String
weakName = "よわい"

usualName :: String
usualName = "ふつう"

strongName :: String
strongName = "つよい"

neuralName :: String
neuralName = "ニューラル"

tacticName :: String
tacticName = "戦術"

-- | A CPU of some strength.
cpu :: String -> String
cpu name = "CPU " <> name

-- | The short name of the `n`th player (from 1).
player :: Int -> String
player n = "P" <> show n

-- | Above the board of a person alone.
score :: String
score = "スコア"

-- | Above a board when there are more players: who plays it, and with which keys.
boardCpu :: String -> String -> String
boardCpu p name = p <> " " <> cpu name

boardWasd :: String -> String
boardWasd p = p <> "（WASD）"

boardArrows :: String -> String
boardArrows p = p <> "（矢印）"

boardPad :: String -> Int -> String
boardPad p n = p <> "（パッド" <> show n <> "）"

-- ---- the controls, on the setup screen ----

-- | The keys named here are set in `Jelly.Keys`: change them together.
helpWatch :: String
helpWatch = "全員CPU：対戦を見て楽しめます"

helpAlone :: String
helpAlone = "操作：←→ 移動 ／ ↓ はやく ／ ↑・X 右回転 ／ Z 左回転 ／ スペース 一気に落とす"

helpWasd :: String
helpWasd = "A D 移動・S はやく・W Q 回転・スペース 一気"

helpArrows :: String
helpArrows = "←→ 移動・↓ はやく・↑ . 回転・Enter 一気"

helpPad :: Int -> String
helpPad n = "ゲームパッド" <> show n

-- | One player's controls, and several players' on one line.
helpLine :: String -> String -> String
helpLine p keys = p <> "：" <> keys

helpLines :: Array String -> String
helpLines = joinWith "　"

-- ---- during and after a game ----

pause :: String
pause = "一時停止"

resume :: String
resume = "つづける"

-- | Over the board when a chain of `n` pops.
chain :: Int -> String
chain n = show n <> "れんさ！"

lost :: String
lost = "まけ…"

won :: String
won = "かち！"

gameOver :: String
gameOver = "ゲームオーバー"

-- | The result of playing alone: points and longest chain.
soloResult :: Int -> Int -> String
soloResult points best = "スコア " <> show points <> "　最大 " <> show best <> " 連鎖"

winner :: String -> String
winner name = name <> " のかち！"

congratulations :: String
congratulations = "おめでとう！"

cpuWon :: String -> String
cpuWon name = cpu name <> " のかち"

-- | Each player's longest chain, after the winner.
longestChains :: Array { player :: String, chain :: Int } -> String
longestChains xs = "　最大連鎖 " <> joinWith "・" (map (\x -> x.player <> " " <> show x.chain) xs)

draw :: String
draw = "ひきわけ"

-- ---- music and backgrounds ----

songLoading :: String -> String
songLoading name = name <> "（よみこみ中）"

songPlaying :: String -> String
songPlaying name = "♪ " <> name

bgmFailed :: String
bgmFailed = "BGMを読み込めませんでした"

bgmOff :: String
bgmOff = "BGM なし"

-- | Choices in the menus of the side panel.
allSongs :: String
allSongs = "全曲じゅんばん"

-- | The `n`th song in the list, with its length.
songChoice :: Int -> String -> String -> String
songChoice n name time = show n <> ". " <> name <> "（" <> time <> "）"

noMusic :: String
noMusic = "なし"

randomBackground :: String
randomBackground = "ゲームごとにランダム"

-- ---- the setup screen ----

-- | The menu of a neural CPU's weights at a seat, and its first choice: the ones on the card.
weightsFor :: String -> String
weightsFor p = p <> "のニューラルCPUの重み"

weightsOnCard :: String -> String
weightsOnCard name = "学習カードの重み（" <> name <> "）"

-- | Under the seats, while the neural CPUs are set to play the teacher's way.
weightsUnused :: String
weightsUnused = "「ニューラル・戦術CPUの思考」が「最強（手本）」のあいだ、重みは使われません"

noRule :: String
noRule = "なし"

ruleChoice :: Int -> String
ruleChoice n = show n <> "連鎖以上"

ruleAlone :: String
ruleAlone = "対戦で使うルールです"

ruleNote :: Int -> String
ruleNote n = show n <> "連鎖未満では、おじゃまを送れません（相殺は可）"

-- | Values beside their sliders: times, a share and a number of garbage jellies.
seconds :: Number -> String
seconds s = show s <> "秒"

millis :: Int -> String
millis n = show n <> "ms"

percent :: Int -> String
percent n = show n <> "%"

alarmFrom :: Int -> String
alarmFrom n = show n <> "個以上"

-- ---- the ordinary CPUs' card ----

-- | What can be set about them: the name of each slider, and what it does.
type Words = { name :: String, hint :: String }

traits ::
  { delay :: Words, stepMs :: Words, drop :: Words, noise :: Words, depth :: Words
  , nextChain :: Words, nextLinks :: Words, nextLow :: Words
  , aim :: Words, links :: Words, low :: Words, danger :: Words, tactics :: Words
  }
traits =
  { delay: { name: "動き出すまで", hint: "新しい組が出てから、動かし始めるまでの時間" }
  , stepMs: { name: "キーを押す間隔", hint: "移動や回転を1回するごとにかかる時間" }
  , drop: { name: "落とし方", hint: "置く場所の上に着いたあとの落とし方" }
  , noise: { name: "判断のぶれ", hint: "大きいほど、置き場所をまちがえやすくなります" }
  , depth: { name: "先読みの深さ", hint: "2組・3組は長い連鎖を狙います。3組は画面に出ていない組も読みます" }
  , nextChain: { name: "先読み：連鎖・得点", hint: "読んだ先の組でできる連鎖を重くみる強さ" }
  , nextLinks: { name: "先読み：くっつける", hint: "「同じ色をくっつける強さ」に掛けて使います" }
  , nextLow: { name: "先読み：低く平ら", hint: "「低く平らに積む強さ」に掛けて使います" }
  , aim: { name: "狙う連鎖", hint: "短い連鎖は、あぶなくなるまでなるべく待ちます" }
  , links: { name: "同じ色をくっつける強さ", hint: "大きいほど、同じ色の隣に置きたがります" }
  , low: { name: "低く平らに積む強さ", hint: "大きいほど、高い列やでこぼこを避けます" }
  , danger: { name: "あぶないと感じる高さ", hint: "×の列がこの高さになると、短い連鎖でも消します" }
  , tactics: { name: "戦術の目", hint: "両方の盤面を読んで決めます。「あり」では、狙う連鎖と各強さは使いません" }
  }

-- | What a set of the ordinary CPUs' settings is called until it is given a name.
cpuSlotName :: Int -> String
cpuSlotName n = "枠" <> show n

-- | The buttons that switch a setting on or off altogether.
onName :: String
onName = "有効"

offName :: String
offName = "無効"

-- | Whether a CPU decides with the tactics' eyes.
tacticsStyle :: Int -> String
tacticsStyle n = if n > 0 then tacticsOn else tacticsOff

tacticsOn :: String
tacticsOn = "あり"

tacticsOff :: String
tacticsOff = "なし"

-- | How a CPU lets its pair down: by itself, with the down key held, or at once.
dropStyle :: Int -> String
dropStyle = case _ of
  0 -> "自然に"
  1 -> "はやく"
  _ -> "一気に"

aimAt :: Int -> String
aimAt n = if n <= 1 then "消せるときに消す" else show n <> "連鎖以上"

rowsHigh :: Int -> String
rowsHigh n = show n <> "段"

-- | The button that undoes what was set for a strength.
resetCpu :: String -> String
resetCpu name = "「" <> name <> "」を初期値に戻す"

-- ---- the neural CPU's card ----

learnedGames :: Int -> String
learnedGames n = "ニューラルCPU：学習ずみ " <> show n <> " 試合"

-- | The button that turns learning while playing on and off (`fixed`: the built-in weights).
learnButton :: { fixed :: Boolean, learn :: Boolean } -> String
learnButton b = "対戦しながら学習：" <> (if b.fixed then "しない（組み込みは固定）" else if b.learn then "する" else "しない")

-- | A set of weights in the list, with its games.
slotChoice :: String -> Int -> String
slotChoice name games = name <> "（" <> show games <> "試合）"

gameCount :: Int -> String
gameCount n = show n <> " 試合"

-- | Names of weights; they are saved with the weights.
builtinWeights :: String
builtinWeights = "組み込み"

newWeights :: String
newWeights = "ニューラル"

imitationWeights :: String
imitationWeights = "手本まね"

copyOf :: String -> String
copyOf name = name <> "のコピー"

longestChainOf :: String -> String
longestChainOf name = name <> "・最長連鎖"

-- | Messages under the card.
practiceStopped :: String
practiceStopped = "自己対戦学習をとめました"

learningReset :: String
learningReset = "学習をリセットしました"

deleted :: String
deleted = "削除しました"

savedFile :: String -> String
savedFile name = "「" <> name <> "」をファイルに保存しました"

savedAll :: String
savedAll = "保存されている重みをすべてファイルに保存しました"

noWeightsInFile :: String
noWeightsInFile = "読み込めるニューラルネットワークがファイルにありません"

loadedWeights :: Int -> String
loadedWeights n = show n <> " 個の重みをファイルから読み込みました"

-- ---- practice and imitation ----

practicing :: Int -> Int -> Array Int -> String
practicing k total points = "自己対戦学習中… " <> show k <> "/" <> show total <> " 試合（直前の対戦 " <> joinWith " 対 " (map show points) <> "）"

practiceInterrupted :: String
practiceInterrupted = "ゲーム開始のため自己対戦学習を中断しました"

practiceDone :: Int -> String
practiceDone total = "自己対戦学習おわり：" <> show total <> " 試合ぶん学習しました"

imitationStart :: Int -> String
imitationStart total = "手本をまねて学習中… 0/" <> show total <> " 局（手本が遊んでいます。最初の1局がおわるまで約20秒かかります）"

-- | Progress after a game of the teacher: boards collected in it, how far the network was
-- | from the teacher's values, boards kept, and seconds left.
imitating :: { done :: Int, total :: Int, boards :: Int, gap :: Number, kept :: Int, left :: Int } -> String
imitating p =
  "手本をまねて学習中… " <> show p.done <> "/" <> show p.total <> " 局（直前の局：集めた盤面 " <> show p.boards
    <> "、手本の点数とのずれ " <> show p.gap <> "／ためた盤面 " <> show p.kept <> "／残り約 " <> show p.left <> " 秒）"

imitationDone :: Int -> String
imitationDone total = "手本まねおわり：" <> show total <> " 局ぶん学習しました"

needsWorker :: String
needsWorker = "手本をまねるには Worker が必要です（サーバー経由で開いてください）"

workerStopped :: String
workerStopped = "Worker が止まったので手本まねを終えました"

-- ---- records ----

recordScore :: String
recordScore = "ハイスコア"

recordChain :: String
recordChain = "最大連鎖"

recordSent :: String
recordSent = "送ったおじゃま"

recordBig :: String
recordBig = "一撃のおじゃま"

recordGroups :: String
recordGroups = "同時消し"

recordPopped :: String
recordPopped = "消した数"

recordClears :: String
recordClears = "全消し"

pointsScored :: Int -> String
pointsScored n = show n <> "点"

chains :: Int -> String
chains n = show n <> "連鎖"

pieces :: Int -> String
pieces n = show n <> "個"

groupsAtOnce :: Int -> String
groupsAtOnce n = show n <> "組"

times :: Int -> String
times n = show n <> "回"

noRecords :: String
noRecords = "まだ記録がありません。にんげんが遊ぶと、ここに並びます。"

watch :: String
watch = "▶ 見る"

-- | How a game went for the person: alone, won, lost or drawn.
match :: forall r. { players :: Int, result :: Int | r } -> String
match m
  | m.players <= 1 = "ひとり"
  | otherwise = show m.players <> "人 " <> (if m.result > 0 then "かち" else if m.result < 0 then "まけ" else "ひきわけ")

totals :: forall r. { games :: Int, wins :: Int, losses :: Int, popped :: Int, sent :: Int, clears :: Int, secs :: Int | r } -> String
totals t = "通算：" <> show t.games <> "試合（" <> show t.wins <> "勝" <> show t.losses <> "敗）　消した数 " <> show t.popped
  <> "　送ったおじゃま " <> show t.sent <> "　全消し " <> show t.clears <> "回　遊んだ時間 " <> show (t.secs / 60) <> "分"

chainTotals :: Array { length :: String, count :: Int } -> String
chainTotals cs = "連鎖の回数：" <> joinWith "　" (map (\c -> c.length <> "連鎖 " <> show c.count) cs)

orLonger :: Int -> String
orLonger n = show n <> "以上の"

replaySpeed :: Int -> String
replaySpeed n = "×" <> show n

replayName :: Int -> String -> String
replayName i name = "P" <> show i <> " " <> name

replayEnd :: String
replayEnd = "おわり"

noReplay :: String
noReplay = "再生なし"

-- | The choices for how far ahead to read, from none.
depths :: Array String
depths = [ "なし", "1組", "2組", "3組" ]

save :: String
save = "保存"

saved :: String
saved = "保存しました"

load :: String
load = "呼出"

loaded :: String
loaded = "呼び出しました"
