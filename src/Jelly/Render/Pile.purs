-- | The settled jellies: which ones join into one body, and how that body is drawn.
-- |
-- | Jellies of the same colour that touch and rest become one blob: each is drawn as a
-- | rounded square slightly grown (`e`) in the dark tone, then the same shapes again in a
-- | vertical gradient (light at the top of the whole blob, dark at the bottom) so the
-- | group reads as one lump. Between neighbours a pinched "neck" is drawn (a curve that
-- | narrows in the middle), and a hole in a 2x2 corner is filled with a circle.
-- | The jellies' faces are drawn separately (`Render.Blob`).
module Jelly.Render.Pile (components, linked, pileKey, drawBodies) where

import Prelude

import Data.Array (foldl, length, replicate, (!!))
import Data.Array.ST as STA
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String.CodeUnits (charAt, fromCharArray)
import Effect (Effect)
import Jelly.Core (Cell, Grid, allCells, cellAt, cellIx, colOf, cols, firstRow, garb, regions, rowOf, rows)
import Jelly.Gfx (Ctx, arc, beginPath, closePath, fill, fillStyle, lineTo, linearFill, moveTo, quadTo, roundRect, wholeCircle)
import Jelly.Render.Blob (palette)

-- | The dark rim around a joined body (a share of a cell), and the shares of the body
-- | that the light colour at its top and the dark at its bottom take (in cells); the base
-- | colour fills the middle.
rimShare :: Number
rimShare = 0.035

lightBand :: Number
lightBand = 0.45

darkFrom :: Number
darkFrom = 0.55

darkBand :: Number
darkBand = 0.35

-- | A cell can join its neighbours when it is resting, visible and not garbage.
joinable :: Grid -> Int -> Int -> Maybe Cell
joinable grid x y = case cellAt grid x y of
  Just c | y >= firstRow && c.oy == 0.0 && not c.pop && c.c /= garb -> Just c
  _ -> Nothing

-- | Whether the cells at (x, y) and (x+dx, y+dy) are both joinable and of one colour.
linked :: Grid -> Int -> Int -> Int -> Int -> Boolean
linked grid x y dx dy = case joinable grid x y, joinable grid (x + dx) (y + dy) of
  Just a, Just b -> a.c == b.c
  _, _ -> false

-- | Groups of linked cells, and the group number of every cell (-1 for none).
components :: Grid -> { comp :: Array Int, groups :: Array (Array Int) }
components grid = { comp, groups }
  where
  groups = regions firstRow (\x y -> isJust (joinable grid x y)) (\x y qx qy -> linked grid x y (qx - x) (qy - y))
  comp = STA.run do
    arr <- STA.unsafeThaw (replicate (cols * rows) (-1))
    forWithIndex_ groups \gid members -> for_ members \i -> STA.poke i gid arr
    pure arr

-- | The shape of a joined body, in cells: the margin inside a cell, the corner radius, the
-- | half-width of a neck at its ends and at its waist, how far it reaches from the edge
-- | between two cells, and the radius of the filling where four meet.
bodyShape :: { margin :: Number, round :: Number, neck :: Number, waist :: Number, reach :: Number, middle :: Number }
bodyShape = { margin: 0.005, round: 0.47, neck: 0.44, waist: 0.35, reach: 0.42, middle: 0.3 }

-- | One jelly's body plus the pinched necks towards linked neighbours.
shape :: Ctx -> Number -> Grid -> Int -> Int -> Number -> Effect Unit
shape g s grid x y e = do
  let
    m = s * bodyShape.margin
    rr = s * bodyShape.round
    h0 = s * bodyShape.neck
    hw = s * bodyShape.waist
    fx = toNumber x
    fy = toNumber y
    x0 = fx * s + m - e
    y0 = (fy - 1.0) * s + m - e
    w = s - 2.0 * (m - e)
    cx = (fx + 0.5) * s
    cy = (fy - 0.5) * s
    a0 = h0 + e
    c = 2.0 * (hw + e) - a0
    l2 = s * bodyShape.reach
  beginPath g
  roundRect g x0 y0 w w (rr + e)
  fill g
  when (linked grid x y 1 0) do
    let bx = (fx + 1.0) * s
    beginPath g
    moveTo g (bx - l2) (cy - a0)
    quadTo g bx (cy - c) (bx + l2) (cy - a0)
    lineTo g (bx + l2) (cy + a0)
    quadTo g bx (cy + c) (bx - l2) (cy + a0)
    closePath g
    fill g
  when (linked grid x y 0 1) do
    let by = fy * s
    beginPath g
    moveTo g (cx - a0) (by - l2)
    quadTo g (cx - c) by (cx - a0) (by + l2)
    lineTo g (cx + a0) (by + l2)
    quadTo g (cx + c) by (cx + a0) (by - l2)
    closePath g
    fill g
  when (linked grid x y 1 0 && linked grid x y 0 1 && linked grid (x + 1) y 0 1 && linked grid x (y + 1) 1 0) do
    beginPath g
    arc g ((fx + 1.0) * s) (fy * s) (s * bodyShape.middle + e) 0.0 wholeCircle
    fill g

-- | Which resting jellies can join, and their colours: the joined bodies depend only on this.
pileKey :: Number -> Grid -> String
pileKey s grid = show s <> fromCharArray (map key allCells)
  where
  key i = case joinable grid (colOf i) (rowOf i) of
    Just c -> fromMaybe '?' (charAt c.c "0123456789")
    Nothing -> '.'

-- | Bodies of joined jellies, with the pinched necks between them.
drawBodies :: Ctx -> Number -> Grid -> Array (Array Int) -> Effect Unit
drawBodies g s grid groups =
  for_ groups \members -> when (length members > 1) do
    let
      first = fromMaybe 0 (members !! 0)
      k = palette (fromMaybe 0 (map _.c (cellIx grid first)))
      ys = map (toNumber <<< rowOf) members
      top = (foldl min (toNumber rows) ys - 1.0) * s
      bot = foldl max 0.0 ys * s
      span = bot - top
    fillStyle g k.d
    for_ members \i -> shape g s grid (colOf i) (rowOf i) (s * rimShare)
    linearFill g 0.0 top 0.0 bot
      [ { o: 0.0, c: k.l }, { o: min lightBand (s * lightBand / span), c: k.b }, { o: max darkFrom (1.0 - s * darkBand / span), c: k.b }, { o: 1.0, c: k.d } ]
    for_ members \i -> shape g s grid (colOf i) (rowOf i) 0.0
