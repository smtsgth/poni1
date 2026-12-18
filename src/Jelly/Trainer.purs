-- | The neural CPU's box on the setup screen: what it has learned, whether play
-- | teaches it more, and practice games against itself in the background.
module Jelly.Trainer (wireTrainer, renderBrain, learnFrom, rememberGame) where

import Prelude

import Data.Array (filter, length)
import Data.Int (fromString)
import Data.String (joinWith)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import Jelly.AI (neuralLevel)
import Jelly.AI.Neural (Memory, fresh, learn, learnRate)
import Jelly.Core (Experience)
import Jelly.App (App)
import Jelly.Dom as D
import Jelly.Settings as S
import Jelly.Train (SelfPlay, finished, newSelfPlay, scores, tick)

-- | The numbers of practice games to choose from, and the one shown first.
counts :: Array Int
counts = [ 10, 20, 50, 100, 200, 500, 1000 ]

defaultCount :: Int
defaultCount = 50

-- | Practice runs in slices of about this many milliseconds so the page stays alive.
sliceMs :: Number
sliceMs = 50.0

-- | Exploration and step size while practising.
practiceExplore :: Number
practiceExplore = 0.05

practiceRate :: Number
practiceRate = 0.005

text :: String -> String -> Effect Unit
text id s = D.byId id >>= (_ `D.setText` s)

-- | Show what the neural CPU has learned and the state of the buttons.
renderBrain :: App -> Effect Unit
renderBrain app = do
  m <- Ref.read app.brain
  g <- Ref.read app.g
  text "nnstat" ("ニューラルCPU：学習ずみ " <> show m.games <> " 試合")
  D.byId "nnlearn" >>= \b -> do
    D.setAttr b "aria-pressed" (show m.learn)
    D.setText b ("対戦しながら学習：" <> (if m.learn then "する" else "しない"))
  D.byId "nntrain" >>= (_ `D.setHidden` g.training)
  D.byId "nnstop" >>= (_ `D.setHidden` not g.training)
  D.byId "nnreset" >>= (_ `D.setHidden` g.training)
  D.byId "nncount" >>= (_ `D.setHidden` g.training)
  D.byId "nnplayers" >>= (_ `D.setHidden` g.training)

keep :: App -> (Memory -> Memory) -> Effect Unit
keep app f = do
  m <- Ref.modify f app.brain
  S.saveBrain m
  renderBrain app

-- | The neural CPU learns from its play while the setting is on.
learnFrom :: App -> Experience -> Effect Unit
learnFrom app e = Ref.modify_ (\m -> if m.learn then m { net = learn learnRate e m.net } else m) app.brain

-- | A finished game counts for every neural CPU that played it; what they learned is kept.
rememberGame :: App -> Effect Unit
rememberGame app = do
  bs <- Ref.read app.boards
  let played = length (filter (\b -> b.cpu == Just neuralLevel) bs)
  when (played > 0) do
    m <- Ref.modify (\x -> if x.learn then x { games = x.games + 1 } else x) app.brain
    S.saveBrain m

-- | Play `total` practice games, a slice at a time, learning from each.
practice :: App -> Int -> Int -> Effect Unit
practice app total players = do
  Ref.modify_ (_ { training = true }) app.g
  renderBrain app
  game 1
  where
  game k = do
    m <- Ref.read app.brain
    seed <- randomInt 1 2000000000
    play k (newSelfPlay m.net practiceExplore practiceRate players seed)
  play k sp = do
    g <- Ref.read app.g
    if not g.training then do
      text "nnprog" "練習をとめました"
      renderBrain app
    else do
      t0 <- D.nowMs
      sp' <- slice t0 sp
      if finished sp' then do
        keep app (\m -> m { net = sp'.net, games = m.games + 1 })
        text "nnprog" ("練習中… " <> show k <> "/" <> show total <> " 試合（直前の対戦 " <> joinWith " 対 " (map show (scores sp')) <> "）")
        if k >= total then do
          Ref.modify_ (_ { training = false }) app.g
          text "nnprog" ("練習おわり：" <> show total <> " 試合ぶん学習しました")
          renderBrain app
        else D.after 0 (game (k + 1))
      else D.after 0 (play k sp')
  slice t0 sp
    | finished sp = pure sp
    | otherwise = do
        let sp' = ticks 20 sp
        t <- D.nowMs
        if t - t0 > sliceMs then pure sp' else slice t0 sp'
  ticks :: Int -> SelfPlay -> SelfPlay
  ticks n sp = if n <= 0 || finished sp then sp else ticks (n - 1) (tick sp)

wireTrainer :: App -> Effect Unit
wireTrainer app = do
  let button id f = D.byId id >>= \el -> D.onClick el f
  button "nnlearn" (keep app (\m -> m { learn = not m.learn }))
  sel <- D.byId "nncount"
  D.setOptions sel (map (\n -> { value: show n, label: show n <> " 試合" }) counts)
  D.setValue sel (show defaultCount)
  pl <- D.byId "nnplayers"
  D.setOptions pl (map (\n -> { value: show n, label: show n <> " 人対戦" }) [ 2, 3, 4 ])
  button "nntrain" do
    n <- D.getValue sel
    ps <- D.getValue pl
    text "nnprog" ""
    practice app (fromMaybe defaultCount (fromString n)) (fromMaybe 2 (fromString ps))
  button "nnstop" (Ref.modify_ (_ { training = false }) app.g)
  button "nnreset" do
    keep app (\m -> fresh { learn = m.learn })
    text "nnprog" "学習をリセットしました"
