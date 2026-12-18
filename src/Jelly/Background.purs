-- | Board backgrounds: a cached painting plus an optional animated layer.
module Jelly.Background (names, animated, draw) where

import Prelude

import Data.Array ((!!))
import Data.Int (floor)
import Data.Maybe (Maybe(..), isJust)
import Effect (Effect)
import Jelly.Background.Paint (Theme)
import Jelly.Background.Patterns (patterns)
import Jelly.Background.Scenes (scenes)
import Jelly.Gfx (Ctx, cached)

names :: Array String
names = map _.name themes

themes :: Array Theme
themes = patterns <> scenes

-- | Whether theme i moves (and so must be painted every frame).
animated :: Int -> Boolean
animated i = case themes !! i of
  Just th -> isJust th.anim
  Nothing -> false

-- | Paint theme i (`tag` names the variant of `marks` in the cache); `marks` adds fixed board details to the cached still layer.
draw :: Ctx -> Int -> String -> Number -> Number -> Number -> Number -> (Ctx -> Number -> Effect Unit) -> Effect Unit
draw g i tag w h s t marks = case themes !! i of
  Nothing -> pure unit
  Just th -> do
    cached ("bg" <> show i <> tag) (floor w) (floor h) (\c -> th.paint c w h s *> marks c s) g
    case th.anim of
      Just a -> a g w h s t
      Nothing -> pure unit
