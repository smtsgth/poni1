-- | What the neural CPU has learned, kept in the app and shown on the page:
-- | the counter and buttons, learning from play, and the progress of practice.
module Jelly.Brain
  ( renderBrain, keep, learnFrom, rememberGame, progress
  ) where

import Prelude

import Data.Array (filter, length)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.AI (neuralLevel)
import Jelly.AI.Neural (Memory, learn, learnRate)
import Jelly.App (App)
import Jelly.Core (Experience)
import Jelly.Dom as D
import Jelly.Settings as S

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
  D.byId "nnlive" >>= (_ `D.setHidden` not g.training)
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

-- | Practice progress, on the setup screen and in the side panel.
progress :: String -> Effect Unit
progress s = text "nnprog" s *> text "nnlivetxt" s
