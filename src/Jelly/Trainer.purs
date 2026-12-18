-- | The neural CPU's box on the setup screen: its buttons and the choices of
-- | how many practice games and how many take part.
module Jelly.Trainer (wireTrainer) where

import Prelude

import Data.Array (head)
import Data.Foldable (for_)
import Data.Int (fromString)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App)
import Jelly.Brain (freshId, keep, progress, useBrain, useNew)
import Jelly.Brains (deleteSlot, newBrain, slots)
import Jelly.Dom as D
import Jelly.Practice (endPractice, practice)

-- | The numbers of practice games to choose from, and the one shown first.
counts :: Array Int
counts = [ 10, 20, 50, 100, 200, 500, 1000 ]

defaultCount :: Int
defaultCount = 50

wireTrainer :: App -> Effect Unit
wireTrainer app = do
  D.onClickId "nnlearn" (keep app (\m -> m { learn = not m.learn }))
  sel <- D.byId "nncount"
  D.setOptions sel (map (\n -> { value: show n, label: show n <> " 試合" }) counts)
  D.setValue sel (show defaultCount)
  pl <- D.byId "nnplayers"
  D.setOptions pl (map (\n -> { value: show n, label: show n <> " 人対戦" }) [ 2, 3, 4 ])
  D.onClickId "nntrain" do
    n <- D.getValue sel
    ps <- D.getValue pl
    progress ""
    practice app (fromMaybe defaultCount (fromString n)) (fromMaybe 2 (fromString ps))
  for_ [ "nnstop", "nnstop2" ] \id -> D.onClickId id (endPractice app "練習をとめました")
  D.onClickId "nnreset" do
    keep app (\m -> (newBrain m.id m.name) { learn = m.learn })
    progress "学習をリセットしました"
  -- saved brains
  D.byId "nnslot" >>= \slotSel -> D.onChange slotSel \v -> for_ (fromString v) (useBrain app)
  D.byId "nnname" >>= \el -> D.onChange el \v -> keep app (_ { name = if v == "" then "ニューラル" else v })
  D.onClickId "nnnew" do
    id <- freshId
    m <- Ref.read app.brain
    useNew app ((newBrain id ("ニューラル" <> show id)) { learn = m.learn })
  D.onClickId "nncopy" do
    m <- Ref.read app.brain
    id <- freshId
    useNew app m { id = id, name = m.name <> "のコピー" }
  D.onClickId "nndel" do
    m <- Ref.read app.brain
    deleteSlot m.id
    rest <- slots
    for_ (head rest) \s -> useBrain app s.id
    progress "削除しました"
