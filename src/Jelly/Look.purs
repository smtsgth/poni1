-- | How the game looks: the colours and proportions of the jellies and their faces, the
-- | pops, lights and chain words, the marks on the board, the next-pair preview, the sizes on
-- | the page and the list of board patterns. This module says what each value means; the
-- | values are in `data/look.json`. The drawing itself is in `Jelly.Render`, the page's
-- | colours in `css/theme.css`, the board patterns in `css/tiles.css`, and the page's pictures in
-- | `data/paintings.json`.
module Jelly.Look where

import Data.Array (last, (!!))
import Data.Maybe (fromMaybe)

-- ---- jelly colours ----

-- | A colour in three tones: the base `b`, the light `l` and the dark `d`, as CSS colours.
type Palette = { b :: String, l :: String, d :: String }

-- | The colours of the jellies: their base, light and dark, for each colour of the game; the
-- | last one is the garbage's.
foreign import colours :: Array Palette

-- | The tones of a jelly's colour number (the garbage's for any that is not known).
palette :: Int -> Palette
palette c = fromMaybe garbageColour (colours !! c)

-- | The last of `colours`.
garbageColour :: Palette
garbageColour = fromMaybe { b: "", l: "", d: "" } (last colours)

-- | The eyes and mouth, the cheeks, the white gloss on a jelly and the white rim of the
-- | jelly being moved.
foreign import faceColour :: String

-- | The blush under the eyes.
foreign import cheekColour :: String

-- | The bright spot at the upper left.
foreign import glossColour :: String

-- | The rim round the pivot of the falling pair.
foreign import heldRimColour :: String

-- ---- the shape and face of a jelly ----

-- | A jelly's radius as a share of a cell: a little over half, so that neighbours touch.
foreign import radiusShare :: Number

-- | A landing jelly wobbles `squashSwings` times as it settles, up to `squashDepth` wider
-- | and narrower.
foreign import squashSwings :: Number

-- | How much wider and narrower a landing jelly gets at most (a share of its size).
foreign import squashDepth :: Number

-- | Eyes close for `blinkFor` seconds every `blinkEvery`; the position of a jelly shifts
-- | its moment (by these seconds per pixel), so that neighbours do not blink together.
foreign import blinkEvery :: Number

-- | How long the eyes stay shut (s).
foreign import blinkFor :: Number

-- | By how many seconds a pixel to the right, or down, shifts the blink.
foreign import blinkShift :: { x :: Number, y :: Number }

-- | How far the eyes and cheeks sit from the middle (in radii).
foreign import eyeSpread :: Number

-- | The same for the cheeks.
foreign import cheekSpread :: Number

-- | The shape of a jelly and its face, in radii from its middle (down and right are positive;
-- | angles in radians). `height` of the body to its width, `line` the thickness of eyes and
-- | mouths, `heldRim` that of the rim of the piece in hand (in cells). `light` is where the
-- | body is lit: the bright spot and its size, how far the shading reaches and where on the way
-- | the plain colour comes. `eye.open` and `eye.shut` are half heights. Garbage has
-- | `crossedEye`s and a wavy mouth (`waver`); the others a `smile`, or a `frown` when worried.
foreign import jelly
  :: { height :: Number
     , line :: Number
     , heldRim :: Number
     , light :: { x :: Number, y :: Number, r :: Number, reach :: Number, middle :: Number }
     , gloss :: { x :: Number, y :: Number, w :: Number, h :: Number, tilt :: Number }
     , eye :: { y :: Number, w :: Number, open :: Number, shut :: Number }
     , crossedEye :: { w :: Number, top :: Number, bottom :: Number }
     , waver :: { w :: Number, y :: Number, bend :: Number, up :: Number, down :: Number }
     , smile :: Mouth
     , frown :: Mouth
     , cheek :: { y :: Number, w :: Number, h :: Number }
     }

-- | A mouth is a piece of a circle: its centre is `y` below the jelly's.
type Mouth = { y :: Number, r :: Number, from :: Number, to :: Number }

-- ---- joined jellies ----

-- | The dark rim around a joined body (a share of a cell), and the shares of the body
-- | that the light colour at its top and the dark at its bottom take (in cells); the base
-- | colour fills the middle.
foreign import rimShare :: Number

-- | How far the light tone reaches down from the top (cells, but at most this share of the
-- | height).
foreign import lightBand :: Number

-- | The dark tone begins at the earliest at this share of the height.
foreign import darkFrom :: Number

-- | How far it reaches up from the bottom (cells).
foreign import darkBand :: Number

-- | The shape of a joined body, in cells: the margin inside a cell, the corner radius, the
-- | half-width of a neck at its ends and at its waist, how far it reaches from the edge
-- | between two cells, and the radius of the filling where four meet.
foreign import bodyShape :: { margin :: Number, round :: Number, neck :: Number, waist :: Number, reach :: Number, middle :: Number }

-- ---- popping and the falling pair ----

-- | A popping jelly wobbles for `wobble` of the pop time (by `wobbleSize`, at
-- | `wobbleRate`), then shrinks away from `shrinkFrom` over `shrink` of it.
foreign import popLook :: { wobble :: Number, wobbleSize :: Number, wobbleRate :: Number, shrink :: Number, shrinkFrom :: Number }

-- | The faint picture of where the pair would land: its size and opacity.
foreign import ghostScale :: Number

-- | How strongly that picture shows (0 to 1).
foreign import ghostAlpha :: Number

-- ---- the lights after a pop: how they move ----

-- | The sizes and speeds below are pixels on a cell this wide.
foreign import designCell :: Number

-- | The speeds are per frame of this many ms.
foreign import frameMs :: Number

-- | The effects stop getting fancier past chain `levelCap`, and there are never more
-- | orbs or stars than these. Curved paths and a ring start at chain `curveFrom`, stars at
-- | `starsFrom`, launches in waves at `wavesFrom`.
foreign import levelCap :: Int

-- | How many orbs one jelly throws for each link of the chain.
foreign import orbsPerLink :: Int

-- | The stars it throws for each link after the first.
foreign import starsPerLink :: Int

-- | From a chain of this many on there is a second, wider ring.
foreign import doubleRingFrom :: Int

-- | The most orbs one jelly throws.
foreign import orbsMax :: Int

-- | The most stars one jelly throws.
foreign import starsMax :: Int

-- | From a chain of this many on, paths curve and a ring appears.
foreign import curveFrom :: Int

-- | From a chain of this many on there are stars.
foreign import starsFrom :: Int

-- | From a chain of this many on the orbs fly off in waves.
foreign import wavesFrom :: Int

-- | The orbs: how unevenly they are spread round, their speed and size (plus up to the
-- | spread), their life in ms (longer for high chains), the gap between waves and how much
-- | the path curves per chain link.
foreign import orbLook ::
  { jitter :: Number, speed :: Number, speedSpread :: Number, size :: Number, sizeSpread :: Number
  , life :: Number, lifeSpread :: Number, lifePerLevel :: Number, waveGap :: Number, swirl :: Number
  }

-- | Into how many waves they are divided.
foreign import waves :: Int

-- | The stars: the same, plus the angle they are turned by, the upward push and their spin.
foreign import starLook ::
  { jitter :: Number, turned :: Number, speed :: Number, speedSpread :: Number, lift :: Number
  , size :: Number, sizeSpread :: Number, spin :: Number, life :: Number, lifePerLevel :: Number
  }

-- | The ring: its first radius in cells, life in ms and growth (cells per ms).
foreign import ringLook :: { size :: Number, life :: Number, growth :: Number }

-- ---- the lights after a pop: how they are drawn ----

-- | The popped jellies' lights: an orb's glow and streak, a star's turn and arms, a ring's
-- | line (sizes are in radii or cells).
foreign import orbGlow :: { size :: Number, alpha :: Number, tailAlpha :: Number, tailWidth :: Number, tail :: Number, head :: Number }

-- | A star: how far it turns in its life, and the length and width of its arms and the size of
-- | its middle.
foreign import starShape :: { turn :: Number, arm :: Number, width :: Number, core :: Number }

-- | The line of a ring: how strongly it shows and how wide it is.
foreign import ringLine :: { alpha :: Number, width :: Number }

-- | The bright middle of an orb and of a star.
foreign import sparkCore :: String

-- ---- chain words ----

-- | How long a chain word stays up, in ms.
foreign import textMs :: Number

-- | Chain words: letter size (in cells), font, how they grow, settle, rise and fade (the
-- | shares of their life), the room kept from the board's edges, and their colours.
foreign import chainWord ::
  { size :: Number, font :: String, grow :: Number, peak :: Number, settle :: Number, settleBy :: Number
  , fadeFrom :: Number, fade :: Number, margin :: Number, rise :: Number, outline :: Number
  , ink :: String, colour :: String
  }

-- ---- marks on the board ----

-- | Grid dots and the cross over the spawn column: colours and sizes (in cells).
foreign import dotColour :: String

-- | The radius of a grid dot.
foreign import dotRadius :: Number

-- | The cross where a pair comes in: its colour, line width and the length of its arms.
foreign import cross :: { colour :: String, width :: Number, arm :: Number }

-- ---- the next pair ----

-- | The preview is drawn at `cell` pixels a cell and then scaled to fit; its layout is
-- | in cells (`small` is the size of the second pair).
foreign import previewLook :: { cell :: Number, width :: Number, x :: Number, first :: Number, second :: Number, small :: Number }

-- ---- where things go on the page, in CSS pixels unless noted (`Jelly.View`) ----

-- | The widest the boards and side panel get together, the margin left and right of the
-- | page and the space around the boards.
foreign import pageMaxWidth :: Number

-- | The margin left and right of the page, both together.
foreign import pageMargin :: Number

-- | The space around the boards, both sides together.
foreign import stageMargin :: Number

-- | Height kept for the rest of the page, for one or several boards, narrow or wide.
foreign import reserved :: { narrowOne :: Number, narrowMany :: Number, wideOne :: Number, wideMany :: Number }

-- | Height of the name and garbage rows above each board.
foreign import headerHeight :: { one :: Number, many :: Number }

-- | A board with its preview is about `widthPerHeight` of its height wide, plus the
-- | well's padding and the gap (`Css.wellPadding`).
foreign import widthPerHeight :: Number

-- | A board never gets lower than this, even if the page must then scroll.
foreign import minBoardHeight :: Number

-- | With this many boards or more, at most `manyBoardsDpr` device pixels are drawn for
-- | each CSS pixel, to keep drawing fast.
foreign import manyBoards :: Int

-- | The pixel ratio used at most from that many boards on.
foreign import manyBoardsDpr :: Number

-- | The pixel ratio used for drawing is kept within these: below 1 would blur, and above 2
-- | costs more than it shows.
foreign import dprRange :: { min :: Number, max :: Number }

-- | The next-pair preview, as shares of the board's height.
foreign import previewShare :: { width :: Number, height :: Number }

-- | Garbage icons: a huge one stands for `hugeGarbage` jellies and a large one for
-- | `largeGarbage`; at most `hugeIconsMax` huge ones are shown.
foreign import hugeGarbage :: Int

-- | How many garbage jellies a large icon stands for.
foreign import largeGarbage :: Int

-- | At most this many huge icons, so that the row does not run over.
foreign import hugeIconsMax :: Int

-- | Columns of boards on a narrow screen with more players than that.
foreign import narrowColumns :: Int

-- ---- messages ----

-- | How long after the last board is lost the winner's result is shown (ms).
foreign import resultDelayMs :: Int

-- | How long the end of a replay stays on screen (ms).
foreign import replayEndMs :: Int

-- | How long a button says that it has done its work (ms).
foreign import saidMs :: Int

-- | The room between the bubble of an explanation and what it is about, and at the window's
-- | edges (CSS pixels).
foreign import bubbleGap :: Number

-- ---- the backgrounds (`Jelly.Backgrounds`) ----

-- | The page painting is the window's size, within these limits (px). Its unit of size is
-- | a `unitsAcross`th of its width, within `unitMin`-`unitMax`.
foreign import pictureMin :: Int

-- | The widest the page's picture is painted; a wider window stretches it.
foreign import pictureMaxWidth :: Int

-- | The highest it is painted.
foreign import pictureMaxHeight :: Int

-- | How many units of size go across the picture.
foreign import unitsAcross :: Number

-- | The smallest that unit gets, on a narrow window.
foreign import unitMin :: Number

-- | The largest, on a wide one.
foreign import unitMax :: Number

-- | A board pattern: its name in the menu, and its code in the stylesheet (`[data-tile=code]`).
type Tile = { code :: String, name :: String }

-- | The board patterns in the order of the menu; the first is the usual one.
foreign import tiles :: Array Tile

-- ---- frames and pictures kept ----

-- | The longest step one frame may take (ms): after a stall the game goes on from where it was,
-- | rather than making up for it with one huge step.
foreign import maxFrameMs :: Number

-- | The first frame has no frame before it to measure from: it counts as one of a 60 Hz screen.
foreign import firstFrameMs :: Number

-- | While a game runs, the settings and the side panel look for what has changed this often (ms).
foreign import partsEveryMs :: Number

-- | While the window is being resized the page's picture is painted only once no other size has
-- | come for this long (ms).
foreign import repaintDelayMs :: Int

-- | How exactly the page's picture is kept (0 to 1): lower is smaller, but shows blotches.
foreign import pictureQuality :: Number

-- | How many small pictures (jellies in every size and mood) are kept ready; past that the store
-- | is emptied and filled anew.
foreign import stampsMax :: Int

-- ---- room ----

-- | How large the picture of a jelly that is kept ready is: this many times the jelly, plus some
-- | pixels, so that rims and glow are not cut off.
foreign import stampRoom :: { times :: Number, plus :: Int }
