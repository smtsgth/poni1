-- | The neural CPU's box on the setup screen: its buttons and the choices of
-- | how many practice games and how many take part.
module Jelly.Trainer (wireTrainer) where

import Prelude

import Data.Array (head)
import Data.Foldable (for_)
import Data.Int (floor, fromString, round, toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (log, log10e, pow)
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.App (App)
import Jelly.Brain (freshId, keep, progress, useBrain, useNew)
import Jelly.Brains (deleteSlot, newBrain, slots)
import Jelly.Dom as D
import Jelly.Practice (endPractice, practice)

-- | The slider runs 0..600 in hundredths of a power of ten, so the number of
-- | practice games goes from 1 up to a million, kept to two significant figures.
countAt :: Int -> Int
countAt pos =
  let
    x = pow 10.0 (toNumber pos / 100.0)
    mag = pow 10.0 (toNumber (max 0 (floor (log x * log10e + 1.0e-9) - 1)))
  in
    max 1 (round (toNumber (round (x / mag)) * mag))

defaultPos :: Int
defaultPos = 170

wireTrainer :: App -> Effect Unit
wireTrainer app = do
  D.onClickId "nnlearn" (keep app (\m -> m { learn = not m.learn }))
  rng <- D.byId "nnrange"
  num <- D.byId "nnnum"
  let
    posOf v = fromMaybe defaultPos (fromString v)
    showCount v = D.setText num (show (countAt (posOf v)) <> " 試合")
  D.setValue rng (show defaultPos)
  showCount (show defaultPos)
  D.onInput rng showCount
  pl <- D.byId "nnplayers"
  D.setOptions pl (map (\n -> { value: show n, label: show n <> " 人対戦" }) [ 2, 3, 4 ])
  D.onClickId "nntrain" do
    n <- D.getValue rng
    ps <- D.getValue pl
    progress ""
    practice app (countAt (posOf n)) (fromMaybe 2 (fromString ps))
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
