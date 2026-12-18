-- | The neural CPU's box on the setup screen: its buttons and the choices of
-- | how many practice games and how many take part.
module Jelly.Trainer (wireTrainer) where

import Prelude

import Data.Foldable (for_)
import Data.Int (fromString)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Jelly.AI.Neural (fresh)
import Jelly.App (App)
import Jelly.Brain (keep, progress)
import Jelly.Dom as D
import Jelly.Practice (endPractice, practice)

-- | The numbers of practice games to choose from, and the one shown first.
counts :: Array Int
counts = [ 10, 20, 50, 100, 200, 500, 1000 ]

defaultCount :: Int
defaultCount = 50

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
    progress ""
    practice app (fromMaybe defaultCount (fromString n)) (fromMaybe 2 (fromString ps))
  for_ [ "nnstop", "nnstop2" ] \id -> button id (endPractice app "練習をとめました")
  button "nnreset" do
    keep app (\m -> fresh { learn = m.learn })
    progress "学習をリセットしました"
