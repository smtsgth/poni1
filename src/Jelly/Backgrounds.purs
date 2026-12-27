-- | The backgrounds. The board has tiled patterns (`tiles`): stylesheet rules on
-- | `[data-tile=code]`, so changing them costs nothing, with only the grid dots painted over
-- | them. The page has pictures (`data/paintings.json`, painted by `Jelly.Paintings`). Painting
-- | one is slow, so it is painted once, at the size of the window, into a still image that lies
-- | behind everything.
module Jelly.Backgrounds
  ( tileAt
  , names, setPage, setPageLater
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array (head, (!!))
import Data.Foldable (for_)
import Data.Int (round, toNumber)
import Data.Maybe (maybe)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Jelly.Dom as D
import Jelly.Gfx (snapshot)
import Jelly.Look (pictureMaxHeight, pictureMaxWidth, pictureMin, tiles, unitMax, unitMin, unitsAcross)
import Jelly.Paintings (paint, pictures)

-- ---- the board ----

-- | The code of the pattern numbered `i`; the first one's if there is none.
tileAt :: Int -> String
tileAt i = maybe "" _.code (tiles !! i <|> head tiles)

-- ---- the page ----

-- | The names of the page's pictures, in the order of the menu.
names :: Array String
names = map _.name pictures

-- | A request is painted only if no other one has come after this long (ms).
repaintDelayMs :: Int
repaintDelayMs = 250

-- | Paint painting i for the current window and set it as the page background.
setPage :: Int -> Effect Unit
setPage i = do
  win <- D.windowSize
  let
    w = max pictureMin (min pictureMaxWidth (round win.w))
    h = max pictureMin (min pictureMaxHeight (round win.h))
    s = max unitMin (min unitMax (toNumber w / unitsAcross))
  url <- snapshot w h \g -> for_ (pictures !! i) \p -> paint p g (toNumber w) (toNumber h) s
  D.bodyAttr "style" ("background:url(" <> url <> ") center/cover no-repeat fixed")

-- | The latest request still waiting, so that a burst of window resizes paints once.
pending :: Ref Int
pending = unsafePerformEffect (Ref.new 0)

-- | Set painting i in a moment, unless another request comes first.
setPageLater :: Int -> Effect Unit
setPageLater i = do
  n <- Ref.modify (_ + 1) pending
  D.after repaintDelayMs do
    cur <- Ref.read pending
    when (cur == n) (setPage i)
