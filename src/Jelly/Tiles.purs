-- | The tiled backgrounds of the board. Each is a stylesheet rule on
-- | `[data-tile=code]`; the canvas over it carries only the grid dots.
module Jelly.Tiles (Tile, tiles, tileAt) where

import Data.Array ((!!))
import Data.Maybe (fromMaybe)

type Tile = { code :: String, name :: String }

tiles :: Array Tile
tiles =
  [ { code: "lemon", name: "レモン" }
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
tileAt i = fromMaybe { code: "lemon", name: "レモン" } (tiles !! i)
