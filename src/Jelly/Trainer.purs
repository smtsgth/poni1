-- | The neural CPU's box on the setup screen: its buttons and the choices of
-- | how many practice games and how many take part.
module Jelly.Trainer (wireTrainer) where

import Prelude

import Data.Array (head)
import Data.Foldable (for_, maximum)
import Data.Int (fromString)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.AI.Neural (Memory)
import Jelly.App (App)
import Jelly.Brain (keep, progress, renderBrain)
import Jelly.Brains (deleteSlot, loadSlot, newBrain, saveSlot, setCurrent, slots)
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
    keep app (\m -> (newBrain m.id m.name) { learn = m.learn })
    progress "学習をリセットしました"
  -- saved brains
  D.byId "nnslot" >>= \slotSel -> D.onChange slotSel \v -> for_ (fromString v) (useBrain app)
  D.byId "nnname" >>= \el -> D.onChange el \v -> keep app (_ { name = if v == "" then "ニューラル" else v })
  button "nnnew" do
    all' <- slots
    let id = 1 + fromMaybe 0 (maximum (map _.id all'))
    m <- Ref.read app.brain
    useNew app ((newBrain id ("ニューラル" <> show id)) { learn = m.learn })
  button "nncopy" do
    m <- Ref.read app.brain
    all' <- slots
    useNew app m { id = 1 + fromMaybe 0 (maximum (map _.id all')), name = m.name <> "のコピー" }
  button "nndel" do
    m <- Ref.read app.brain
    deleteSlot m.id
    rest <- slots
    for_ (head rest) \s -> useBrain app s.id
    progress "削除しました"

-- | Switch to a saved brain.
useBrain :: App -> Int -> Effect Unit
useBrain app id = do
  cur <- Ref.read app.brain
  loaded <- loadSlot id
  for_ loaded \s -> do
    setCurrent id
    Ref.write { id, name: s.name, net: s.net, games: s.games, learn: cur.learn } app.brain
    renderBrain app

-- | Save a new brain and switch to it.
useNew :: App -> Memory -> Effect Unit
useNew app m = do
  saveSlot m
  setCurrent m.id
  Ref.write m app.brain
  renderBrain app
