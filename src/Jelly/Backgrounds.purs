-- | The backgrounds. The board has tiled patterns (stylesheet rules on
-- | `[data-tile=code]`, with only the grid dots painted over them); the page has
-- | paintings, drawn once at the size of the window and laid behind everything
-- | as a still image.
module Jelly.Backgrounds
  ( Tile, tiles, tileAt
  , names, setPage, setPageLater
  ) where

import Prelude

import Data.Array ((!!))
import Data.Foldable (for_)
import Data.Int (round, toNumber)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Jelly.Background.Paint (Theme)
import Jelly.Background.Patterns (patterns)
import Jelly.Background.Scenes (scenes)
import Jelly.Dom as D
import Jelly.Gfx (Ctx, snapshot)

-- ---- the board ----

type Tile = { code :: String, name :: String }

-- | The first (default) board pattern.
lemon :: Tile
lemon = { code: "lemon", name: "レモン" }

tiles :: Array Tile
tiles =
  [ lemon
  , { code: "strawberry", name: "いちご" }
  , { code: "soda", name: "ソーダ" }
  , { code: "melon", name: "メロン" }
  , { code: "sky", name: "そら" }
  , { code: "candy", name: "キャンディ" }
  , { code: "gingham", name: "ギンガム" }
  , { code: "heart", name: "ハート" }
  , { code: "star", name: "ほし" }
  , { code: "flower", name: "おはな" }
  , { code: "clover", name: "クローバー" }
  , { code: "wave", name: "なみ" }
  , { code: "rainbow", name: "にじ" }
  , { code: "note", name: "おんぷ" }
  , { code: "scale", name: "うろこ" }
  ]

tileAt :: Int -> Tile
tileAt i = fromMaybe lemon (tiles !! i)

-- ---- the page ----

names :: Array String
names = map _.name themes

themes :: Array Theme
themes = patterns <> scenes

-- | The page paintings are made of two lists: `patterns` (bright repeating patterns) and
-- | `scenes` (landscapes), each entry a name and a function that paints it at a given size.
-- | Painting is slow, so `setPage` paints once into an image, turns it into a data URL and
-- | uses it as a fixed page background; `setPageLater` waits `repaintDelayMs` so that a burst
-- | of window resizes causes one repaint, not many. The board's own tiles are different: they
-- | are CSS rules on `data-tile`, so changing them costs nothing.
-- |
-- | Paint theme i as a still picture w by h, drawn with cell-size unit s.
paintStill :: Ctx -> Int -> Number -> Number -> Number -> Effect Unit
paintStill g i w h s = for_ (themes !! i) \th -> th.paint g w h s

-- | The page painting is the window's size, within these limits (px). Its unit of size is
-- | a `unitsAcross`th of its width, within `unitMin`-`unitMax`.
pageMin :: Int
pageMin = 320

pageMaxWidth :: Int
pageMaxWidth = 1920

pageMaxHeight :: Int
pageMaxHeight = 1200

unitsAcross :: Number
unitsAcross = 12.0

unitMin :: Number
unitMin = 48.0

unitMax :: Number
unitMax = 110.0

-- | A request is painted only if no other one has come after this long (ms).
repaintDelayMs :: Int
repaintDelayMs = 250

-- | Paint painting i for the current window and set it as the page background.
setPage :: Int -> Effect Unit
setPage i = do
  win <- D.windowSize
  let
    w = max pageMin (min pageMaxWidth (round win.w))
    h = max pageMin (min pageMaxHeight (round win.h))
    s = max unitMin (min unitMax (toNumber w / unitsAcross))
  url <- snapshot w h \g -> paintStill g i (toNumber w) (toNumber h) s
  D.bodyAttr "style" ("background:url(" <> url <> ") center/cover no-repeat fixed")

-- | The latest request still waiting, so that a burst of window resizes paints once.
pending :: Ref Int
pending = unsafePerformEffect (Ref.new 0)

-- | Set painting i soon, unless another request comes first.
setPageLater :: Int -> Effect Unit
setPageLater i = do
  n <- Ref.modify (_ + 1) pending
  D.after repaintDelayMs do
    cur <- Ref.read pending
    when (cur == n) (setPage i)
