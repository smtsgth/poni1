-- | The whole-page background: one of the paintings, drawn once at the size of
-- | the window and laid behind everything as a still image.
module Jelly.PageBg (setPage, setPageLater) where

import Prelude

import Data.Int (round, toNumber)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Jelly.Background as BG
import Jelly.Dom as D
import Jelly.Gfx (snapshot)

-- | Paint painting i for the current window and set it as the page background.
setPage :: Int -> Effect Unit
setPage i = do
  win <- D.windowSize
  let
    w = max 320 (min 1920 (round win.w))
    h = max 320 (min 1200 (round win.h))
    s = max 48.0 (min 110.0 (toNumber w / 12.0))
  url <- snapshot w h \g -> BG.paintStill g i (toNumber w) (toNumber h) s
  D.bodyAttr "style" ("background:url(" <> url <> ") center/cover no-repeat fixed")

-- | The latest request still waiting, so that a burst of window resizes paints once.
pending :: Ref Int
pending = unsafePerformEffect (Ref.new 0)

-- | Set painting i soon, unless another request comes first.
setPageLater :: Int -> Effect Unit
setPageLater i = do
  n <- Ref.modify (_ + 1) pending
  D.after 250 do
    cur <- Ref.read pending
    when (cur == n) (setPage i)
