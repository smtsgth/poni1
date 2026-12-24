-- | The brain in use (`app.brain`, a `Memory`: number, name, network, games, whether it
-- | learns) is held in memory while the game runs. This module changes it (`keep`,
-- | `learnFrom`, `rememberGame`, `useBrain`, `useNew`), saves it to the browser (through
-- | `Jelly.Brains`) and shows it on the setup screen (`renderBrain`). While a practice runs
-- | `renderBrain` hides the buttons that must not be used meanwhile.
-- |
-- | What the neural CPU has learned, kept in the app and shown on the page:
-- | the counter and buttons, learning from play, and the progress of practice.
module Jelly.Brain
  ( renderBrain, keep, learnFrom, rememberGame, progress
  , useBrain, useNew, freshId
  ) where

import Prelude

import Data.Array (any, filter, length)
import Data.Foldable (for_, maximum)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Jelly.AI (neuralLevel)
import Jelly.AI.Neural (Memory, learn, learnRate)
import Jelly.App (App)
import Jelly.Core (Experience)
import Jelly.Dom as D
import Jelly.Brains (builtinId, openBrain, saveSlot, setCurrent, slots)

-- | Set the text of the element with this id.
text :: String -> String -> Effect Unit
text id s = D.byId id >>= (_ `D.setText` s)

-- | Show what the neural CPU has learned and the state of the buttons.
renderBrain :: App -> Effect Unit
renderBrain app = do
  m <- Ref.read app.brain
  g <- Ref.read app.g
  text "nnstat" ("ニューラルCPU：学習ずみ " <> show m.games <> " 試合")
  -- the built-in weights are never changed, so what would change them is off or hidden
  let fixed = m.id == builtinId
  D.byId "nnlearn" >>= \b -> do
    D.setAttr b "aria-pressed" (show m.learn)
    D.setText b ("対戦しながら学習：" <> (if fixed then "しない（組み込みは固定）" else if m.learn then "する" else "しない"))
  -- the saved brains, the one in use, and its name
  stored <- slots
  -- a brain nobody has saved yet still appears in the list
  let saved = if any (\s -> s.id == m.id) stored then stored else stored <> [ { id: m.id, name: m.name, games: m.games } ]
  sel <- D.byId "nnslot"
  D.setOptions sel (map (\s -> { value: show s.id, label: s.name <> "（" <> show s.games <> "試合）" }) saved)
  D.setValue sel (show m.id)
  D.byId "nnname" >>= (_ `D.setValue` m.name)
  D.byId "nndel" >>= (_ `D.setHidden` (g.training || fixed))
  for_ [ "nnslot", "nnnew", "nncopy", "nnfiles" ] \id -> D.byId id >>= (_ `D.setHidden` g.training)
  D.byId "nnname" >>= (_ `D.setHidden` (g.training || fixed))
  D.byId "nnlive" >>= (_ `D.setHidden` not g.training)
  D.byId "nntrain" >>= (_ `D.setHidden` g.training)
  D.byId "nnimit" >>= (_ `D.setHidden` g.training)
  D.byId "nnstop" >>= (_ `D.setHidden` not g.training)
  D.byId "nnreset" >>= (_ `D.setHidden` (g.training || fixed))
  D.byId "nncount" >>= (_ `D.setHidden` g.training)
  D.byId "nnplayers" >>= (_ `D.setHidden` g.training)

-- | Change the brain in use, save it and show it.
keep :: App -> (Memory -> Memory) -> Effect Unit
keep app f = do
  m <- Ref.modify f app.brain
  saveSlot m
  renderBrain app

-- | The neural CPU learns from its play while the setting is on: one step of
-- | temporal-difference learning (`Neural.learn`) from each placement's experience.
learnFrom :: App -> Experience -> Effect Unit
learnFrom app e = Ref.modify_ (\m -> if m.learn then m { net = learn learnRate e m.net } else m) app.brain

-- | (The brain is saved when the game ends, not after every step, to spare the storage.)
-- | A finished game counts for every neural CPU that played it; what they learned is kept.
rememberGame :: App -> Effect Unit
rememberGame app = do
  bs <- Ref.read app.boards
  let played = length (filter (\b -> b.cpu == Just neuralLevel) bs)
  when (played > 0) do
    m <- Ref.modify (\x -> if x.learn then x { games = x.games + 1 } else x) app.brain
    saveSlot m

-- | Practice progress, on the setup screen and in the side panel.
progress :: String -> Effect Unit
progress s = text "nnprog" s *> text "nnlivetxt" s

-- | The next unused slot number.
freshId :: Effect Int
freshId = do
  all' <- slots
  pure (1 + fromMaybe 0 (maximum (map _.id all')))

-- | Switch to a saved brain.
useBrain :: App -> Int -> Effect Unit
useBrain app id = do
  loaded <- openBrain id
  for_ loaded \m -> do
    setCurrent id
    Ref.write m app.brain
    renderBrain app

-- | Save a new brain and switch to it.
useNew :: App -> Memory -> Effect Unit
useNew app m = do
  saveSlot m
  setCurrent m.id
  Ref.write m app.brain
  renderBrain app
