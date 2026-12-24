-- | The words the game shows: change the wording here. Not here are the fixed words of the
-- | page (in `index.html`) and the names of the songs (`Jelly.Music.Songs`) and of the
-- | backgrounds (`Jelly.Backgrounds`, `Jelly.Background.*`), which stay beside their data.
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

noRule :: String
noRule = "なし"

ruleChoice :: Int -> String
ruleChoice n = show n <> "連鎖以上"

ruleAlone :: String
ruleAlone = "対戦で使うルールです"

ruleNote :: Int -> String
ruleNote n = show n <> "連鎖未満では、おじゃまを送れません（相殺は可）"

-- | A time, and a number of garbage jellies, beside their sliders.
seconds :: Number -> String
seconds s = show s <> "秒"

alarmFrom :: Int -> String
alarmFrom n = show n <> "個以上"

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
