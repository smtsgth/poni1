-- | The paintings used as the whole-page background (still pictures).
module Jelly.Background (names, paintStill) where

import Prelude

import Data.Array ((!!))
import Data.Foldable (for_)
import Effect (Effect)
import Jelly.Background.Paint (Theme)
import Jelly.Background.Patterns (patterns)
import Jelly.Background.Scenes (scenes)
import Jelly.Gfx (Ctx)

names :: Array String
names = map _.name themes

themes :: Array Theme
themes = patterns <> scenes

-- | Paint theme i as a still picture w by h, drawn with cell-size unit s.
paintStill :: Ctx -> Int -> Number -> Number -> Number -> Effect Unit
paintStill g i w h s = for_ (themes !! i) \th -> th.paint g w h s
