-- | Drawing of boards, jellies and the next-pair preview. The colours, sizes and timings of
-- | what is drawn are in `Jelly.Look`.
-- |
-- | A board is painted in layers, from back to front:
-- |   1. `bg`, a canvas under the board on the page: the grid dots and the cross over
-- |      the spawn column. Painted again only when the dot setting or the size changes.
-- |   2. `pile`, an off-screen canvas holding the bodies of joined jellies (`drawBodies`).
-- |      Painted again only when the resting jellies change (`pileKey`).
-- |   3. `rest`, another off-screen canvas: the pile with the jellies that do not move on it,
-- |      each with its face (`blob`). Painted again only when one of them changes or blinks
-- |      (`restKey`), and copied onto the board each frame.
-- |   4. the jellies that move, moved by their offset `oy` while they fall, squashed by `sq` as
-- |      they land, and shrunk while popping.
-- |   5. the falling pair with a faint ghost of where it would land.
-- |   6. flying lights (`parts`) and chain words (`texts`).
-- | A board on which nothing moves is not drawn again at all.
-- | Sizes are in pixels: `s` is the width of one cell; the board is `cols` cells wide and
-- | `visibleRows` high. `now` is the time in ms; it only drives the blinking.
module Jelly.Render (Layers, Keys, blank, drawBoard, drawNext, nextKey) where

import Prelude

import Data.Array (filter, foldl, length, null, (!!), (..))
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (ceil, floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (cos, pi, sin)
import Data.String.CodeUnits (charAt, fromCharArray)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Unsafe.Reference (unsafeRefEq)
import Jelly.Core (Board, Cell, Grid, Pair, Phase(..), allCells, cellAt, cellIx, colOf, coloursOf, cols, firstRow, garb, groupsOf, rowOf, rows, spawnX, spawnY, visibleRows)
import Jelly.Effects (fullTurn, sparkOrb, sparkStar)
import Jelly.Gfx (CanvasEl, Ctx, arc, beginPath, circle, clearRect, closePath, crossLines, drawCanvas, ellipse, fill, fillStyle, fillText, font, globalAlpha, lineTo, lineWidth, linearFill, moveTo, oval, quadTo, radialFill, restore, roundCaps, roundRect, save, scale, segment, stamp, stroke, strokeStyle, strokeText, translate, wholeCircle)
import Jelly.Logic (Env, childOf, fallOffset, ghostCells, inDanger, pairAt)
import Jelly.Look (blinkEvery, blinkFor, blinkShift, bodyShape, chainWord, cheekColour, cheekSpread, cross, darkBand, darkFrom, dotColour, dotRadius, eyeSpread, faceColour, ghostAlpha, ghostScale, glossColour, heldRimColour, jelly, lightBand, orbGlow, palette, popLook, previewLook, radiusShare, rimShare, ringLine, sparkCore, squashDepth, squashSwings, stampRoom, starShape, textMs)

-- | Extra canvases behind and for one board, and what each one shows now.
-- | `bg` lies under the board on the page; `pile` and `rest` are off-screen.
type Layers =
  { bg :: Ctx
  , pile :: Ctx
  , pileEl :: CanvasEl
  , rest :: Ctx
  , restEl :: CanvasEl
  , keys :: Ref Keys
  }

-- | What each canvas shows: whether there are dots (`bg`), which bodies are joined (`pile`, see
-- | `pileKey`) and how each resting jelly looks (`rest`, see `restKey`). `grid` is the grid seen
-- | last and `moving` its cells that move. `plain` says that the board itself shows nothing but
-- | the resting jellies. When the size changes, everything is `blank` again.
type Keys =
  { bg :: Maybe Boolean, pile :: String, rest :: String
  , grid :: Grid, moving :: Array Int, plain :: Boolean
  }

-- | Nothing painted yet: every canvas is blank.
blank :: Keys
blank = { bg: Nothing, pile: "", rest: "", grid: [], moving: [], plain: false }

-- | Draw a board on `g`. The layer underneath carries the grid dots and the
-- | cross over the spawn column; it is painted again only when they change.
drawBoard :: Layers -> Ctx -> Number -> Number -> Env -> Board -> Effect Unit
drawBoard layers g s now env b = do
  let
    w = toNumber cols * s
    h = toNumber visibleRows * s
  keys <- Ref.read layers.keys
  -- the dots and the cross are painted again only when the setting changes
  when (keys.bg /= Just env.grid) do
    clearRect layers.bg 0.0 0.0 w h
    boardMarks env.grid layers.bg s
    Ref.write keys { bg = Just env.grid } layers.keys
  { fresh, moving } <- paintRest layers s now b.grid worried
  let
    plain = null moving && not (hasPiece b) && null b.parts && null b.texts
  -- nothing to do when the board shows just this already
  unless (plain && keys.plain && not fresh) do
    clearRect g 0.0 0.0 w h
    -- from the back to the front
    drawCanvas g layers.restEl 0.0 0.0
    for_ moving (drawCell g s now b.grid worried (popped (b.popT / max 1.0 env.pop)))
    drawPiece g s now env b
    drawParticles g s b
    drawTexts g s w b
  when (plain /= keys.plain) $ Ref.modify_ (_ { plain = plain }) layers.keys
  where
  worried = inDanger b

-- | How large a vanishing jelly is at `t`, the share of its time that is over: it wobbles for a
-- | while, then shrinks to nothing.
popped :: Number -> Number
popped t
  | t < popLook.wobble = 1.0 + popLook.wobbleSize * sin (t * popLook.wobbleRate)
  | otherwise = max 0.0 (1.0 - (t - popLook.wobble) / popLook.shrink) * popLook.shrinkFrom

-- | A jelly in its place that is neither squashed nor vanishing looks the same until it blinks.
resting :: Cell -> Boolean
resting c = c.oy == 0.0 && c.sq == 0.0 && not c.pop

-- | Bring the canvases with the pile and the resting jellies up to date: whether anything had
-- | changed (`fresh`), and the cells that move.
paintRest :: Layers -> Number -> Number -> Grid -> Boolean -> Effect { fresh :: Boolean, moving :: Array Int }
paintRest layers s now grid worried = do
  keys <- Ref.read layers.keys
  let
    -- most of the time it is the very same grid as in the last frame
    same = unsafeRefEq grid keys.grid
    pile = if same then keys.pile else pileKey grid
    moving = if same then keys.moving else filter (\i -> maybe false (not <<< resting) (cellIx grid i)) allCells
    rest = pile <> restKey s now grid worried
    changed = keys.rest /= rest
    clean c = clearRect c 0.0 0.0 (toNumber cols * s) (toNumber visibleRows * s)
  -- the joined bodies are painted only when the pile has changed
  when (keys.pile /= pile) do
    clean layers.pile
    drawBodies layers.pile s grid
  when changed do
    clean layers.rest
    drawCanvas layers.rest layers.pileEl 0.0 0.0
    for_ allCells \i -> when (maybe false resting (cellIx grid i)) $ drawCell layers.rest s now grid worried 1.0 i
  when (changed || not same) $ Ref.write keys { pile = pile, rest = rest, grid = grid, moving = moving } layers.keys
  pure { fresh: changed, moving }

-- | The jelly in cell `i`, in the middle of its cell (`middleY`) or as far above as it still has
-- | to fall; `size` is for one that is vanishing. Nothing for an empty cell.
drawCell :: Ctx -> Number -> Number -> Grid -> Boolean -> Number -> Int -> Effect Unit
drawCell g s now grid worried size i = for_ (cellIx grid i) \c -> do
  let
    x = colOf i
    y = rowOf i
    py = middleY s (toNumber y + c.oy)
    -- one that is joined to others has its body in the pile already: only its face is left, and
    -- the gloss on those at the upper left of the group
    above = linked grid x y 0 (-1)
    before = linked grid x y (-1) 0
    joined = above || before || linked grid x y 1 0 || linked grid x y 0 1
  -- (rows above the edge are not drawn)
  when (py >= -s / 2.0) $ blob g s now (middleX s x) py c.c opts
    { scale = if c.pop then size else 1.0
    , sq = c.sq, worried = worried, faceOnly = joined, gloss = joined && not above && not before
    }

-- | Whether a pair is falling.
hasPiece :: Board -> Boolean
hasPiece b = b.phase == Fall && isJust b.cur

-- | The falling pair and, faintly, where it would land.
drawPiece :: Ctx -> Number -> Number -> Env -> Board -> Effect Unit
drawPiece g s now env b = case b.cur of
  Just cur | b.phase == Fall -> do
    let
      Tuple cx cy = childOf cur
      ghost = opts { noFace = true, scale = ghostScale }
      f = fallOffset env b
    globalAlpha g ghostAlpha
    -- where it would land, faint and without a face
    for_ (ghostCells b) \p -> blob g s now (middleX s p.x) (middleY s (toNumber p.y)) p.c ghost
    globalAlpha g 1.0
    -- the one that is steered has a light rim
    blob g s now (middleX s cx) (middleY s (toNumber cy + f)) cur.b opts
    blob g s now (middleX s cur.x) (middleY s (toNumber cur.y + f)) cur.a opts { glow = true }
  _ -> pure unit

-- | The middle of column `x`, and of row `y` (which may lie between two rows). Row 0 is hidden
-- | above the top edge, so its middle is half a cell above it.
middleX :: Number -> Int -> Number
middleX s x = (toNumber x + 0.5) * s

-- | The middle of a row.
middleY :: Number -> Number -> Number
middleY s y = (y - 0.5) * s

-- | The angle between the two arms of a star.
quarterTurn :: Number
quarterTurn = 1.5708

-- | Lights flying off popped jellies: orbs with trails, stars and rings. `l` is how much
-- | life is left, from 1 to 0, and `d` a delay before one appears.
drawParticles :: Ctx -> Number -> Board -> Effect Unit
drawParticles g s b = unless (null b.parts) do
  roundCaps g
  for_ b.parts \p -> when (p.d <= 0.0) do
    let
      x = p.x * s
      y = p.y * s
      r = p.r * s
      k = (palette p.c)
      a = max 0.0 p.l
      orb = do
        -- soft glow, a streak behind, then a bright head
        globalAlpha g (a * orbGlow.alpha)
        circle g x y (r * orbGlow.size) k.b
        globalAlpha g (a * orbGlow.tailAlpha)
        strokeStyle g k.b
        lineWidth g (r * orbGlow.tailWidth * a)
        segment g (x - p.vx * orbGlow.tail * s) (y - p.vy * orbGlow.tail * s) x y
        globalAlpha g a
        circle g x y (r * orbGlow.head * a) sparkCore
      star = do
        -- a four-point star turning slowly
        let
          -- it turns with the time gone and shrinks with the time left; an arm is a line through
          -- the middle
          turn = (1.0 - p.l) * starShape.turn
          arm = r * starShape.arm * a
          ray ang = segment g (x - cos ang * arm) (y - sin ang * arm) (x + cos ang * arm) (y + sin ang * arm)
        globalAlpha g a
        strokeStyle g k.l
        lineWidth g (r * starShape.width)
        ray turn
        ray (turn + quarterTurn)
        circle g x y (r * starShape.core) sparkCore
      ring = do
        -- a circle that gets thinner as it widens (`ageParticles` makes `r` grow)
        globalAlpha g (a * ringLine.alpha)
        strokeStyle g k.l
        lineWidth g (s * ringLine.width * a)
        beginPath g
        arc g x y r 0.0 fullTurn
        stroke g
    if p.k == sparkOrb then orb else if p.k == sparkStar then star else ring
  globalAlpha g 1.0

-- | Chain words that pop up and fade, kept inside the board's width `w`. A word grows,
-- | settles, drifts up and fades out (`chainWord`).
drawTexts :: Ctx -> Number -> Number -> Board -> Effect Unit
drawTexts g s w b = unless (null b.texts) do
  font g (show (floor (s * chainWord.size)) <> "px " <> chainWord.font)
  for_ b.texts \t -> do
    let
      k = t.t / textMs
      -- it springs up past its size, then settles; `k` is the share of its time that is over
      sc
        | k < chainWord.grow = k / chainWord.grow * chainWord.peak
        | otherwise = chainWord.peak - chainWord.settleBy * min 1.0 ((k - chainWord.grow) / chainWord.settle)
      edge = s * chainWord.margin
    save g
    globalAlpha g (1.0 - max 0.0 ((k - chainWord.fadeFrom) / chainWord.fade))
    -- kept inside the board at the sides, and rising
    translate g (min (max (t.x * s) edge) (w - edge)) (t.y * s - k * s * chainWord.rise)
    scale g sc sc
    lineWidth g (s * chainWord.outline)
    strokeStyle g chainWord.ink
    strokeText g t.s 0.0 0.0
    fillStyle g chainWord.colour
    fillText g t.s 0.0 0.0
    restore g

-- | Grid dots (if `dots`) and the cross over the spawn column, painted into the cached background.
boardMarks :: Boolean -> Ctx -> Number -> Effect Unit
boardMarks dots g s = do
  fillStyle g dotColour
  -- a dot in the middle of every cell
  when dots $ for_ (firstRow .. (rows - 1)) \y -> for_ (0 .. (cols - 1)) \x -> do
    beginPath g
    arc g (middleX s x) (middleY s (toNumber y)) (s * dotRadius) 0.0 wholeCircle
    fill g
  -- the cross on the cell that must stay free
  strokeStyle g cross.colour
  lineWidth g (s * cross.width)
  roundCaps g
  let
    mx = middleX s spawnX
    my = middleY s (toNumber spawnY)
    q = s * cross.arm
  crossLines g (mx - q) (my - q) (mx + q) (my + q)

-- ---- the next pairs ----

-- | Everything the preview shows; it needs drawing again only when this changes.
nextKey :: Number -> Env -> Board -> String
nextKey now env b
  | showsNext b = show (coloursOf (nextPairs env b)) <> show (blinking (now / 1000.0))
  | otherwise = ""

-- | A board shows the pairs to come while it is played.
showsNext :: Board -> Boolean
showsNext b = b.alive && b.phase /= Idle

-- | The two pairs that come after the one in hand.
nextPairs :: Env -> Board -> Array Pair
nextPairs env b = map (pairAt env) [ b.qi, b.qi + 1 ]

-- | Next two pairs, stacked vertically. The jellies blink together.
drawNext :: Ctx -> Number -> Number -> Number -> Env -> Board -> Effect Unit
drawNext g w h now env b = do
  clearRect g 0.0 0.0 w h
  when (showsNext b) do
    let
      s = previewLook.cell
      sc = w / (s * previewLook.width)
    save g
    scale g sc sc
    forWithIndex_ (nextPairs env b) \i p -> do
      save g
      translate g (s * previewLook.x) (if i == 0 then s * previewLook.first else s * previewLook.second)
      let z = if i == 0 then 1.0 else previewLook.small
      scale g z z
      blob g s now 0.0 0.0 p.b opts
      translate g 0.0 s -- drawn at the same spot so both blink together
      blob g s now 0.0 0.0 p.a opts
      restore g
    restore g

-- ---- one jelly ----

-- Each colour has three tones (`Jelly.Look.palette`): `l` light for the highlight, `b` base,
-- `d` dark for the rim. The body is a radial gradient from light at the upper left to dark at
-- the edge, with a white gloss, a face (two eyes, a mouth, cheeks; garbage gets crossed eyes)
-- and a squash (`sq`: 1 right after landing, fading to 0, a damped wobble that is wider when
-- low and narrower when tall).
--
-- Drawing is the costliest part of a frame, so a jelly that is plain (not squashed, normal
-- size) is painted once into a small picture (`stamp`, keyed by every option that changes how
-- it looks) and copied. Only squashed, popping or glowing jellies are painted afresh.

-- | `scale` size (popping shrinks it); `sq` squash from 0 to 1; `glow` white rim for the
-- | piece in hand; `faceOnly` only the face, as `drawBodies` draws the body of a
-- | joined group; `gloss` the highlight a joined group shows on its upper-left corner;
-- | `noFace` for the landing ghost; `worried` a frown when the stack is near the top.
type BlobOpts =
  { scale :: Number, sq :: Number, glow :: Boolean, faceOnly :: Boolean
  , gloss :: Boolean, noFace :: Boolean, worried :: Boolean
  }

-- | A jelly as it usually is.
opts :: BlobOpts
opts = { scale: 1.0, sq: 0.0, glow: false, faceOnly: false, gloss: false, noFace: false, worried: false }

-- | Draw one jelly centred at (x, y). Plain resting jellies come from a
-- | picture painted once; squashed, glowing or popping ones are drawn afresh.
blob :: Ctx -> Number -> Number -> Number -> Number -> Int -> BlobOpts -> Effect Unit
blob g s now x y c o =
  if o.sq == 0.0 && (o.scale == 1.0 || o.noFace) then do
    -- a plain one is copied from its picture; the key names all that changes how it looks
    let
      n = ceil (s * o.scale * stampRoom.times) + stampRoom.plus
      half = toNumber n / 2.0
      key = "blob" <> show c <> "/" <> show s <> "/" <> show o.scale <> "/" <> show blink
        <> show o.worried <> show o.faceOnly <> show o.gloss <> show o.noFace <> show o.glow
    stamp key n n (\sg -> translate sg half half *> paintBlob sg s c o blink) g
      -- (on whole pixels, which keeps the copy sharp)
      (toNumber (floor (x - half + 0.5))) (toNumber (floor (y - half + 0.5)))
  else do
    -- one that is squashed or shrinking is painted as it is right now
    save g
    translate g x y
    paintBlob g s c o blink
    restore g
  where
  blink = blinkingAt now x y

-- | Whether a jelly drawn at (x, y) has its eyes closed: each place blinks at its own time.
blinkingAt :: Number -> Number -> Number -> Boolean
blinkingAt now x y = blinking (now / 1000.0 + x * blinkShift.x + y * blinkShift.y)

-- | Eyes close briefly every `blinkEvery` seconds; `phase` is in seconds.
blinking :: Number -> Boolean
blinking phase = phase - blinkEvery * toNumber (floor (phase / blinkEvery)) < blinkFor

-- | Paint one jelly around (0, 0): the lit body, the gloss, then the face. While it is squashed
-- | (`o.sq`) it gets wider and lower by turns, standing on the same ground.
paintBlob :: Ctx -> Number -> Int -> BlobOpts -> Boolean -> Effect Unit
paintBlob g s c o blink = do
  save g
  translate g 0.0 (r * (1.0 - tall))
  scale g wide tall
  unless o.faceOnly body
  when (not o.faceOnly || o.gloss) do
    fillStyle g glossColour
    oval g (r * gloss.x) (r * gloss.y) (r * gloss.w) (r * gloss.h) gloss.tilt
  unless o.noFace do
    fillStyle g faceColour
    strokeStyle g faceColour
    lineWidth g (r * jelly.line)
    roundCaps g
    if c == garb then crossedFace else face
  restore g
  where
  { light, gloss, eye, crossedEye, waver, cheek } = jelly
  k = palette c
  r = s * radiusShare * o.scale
  -- the squash: as much wider as it is lower
  squash = sin ((1.0 - o.sq) * pi * squashSwings) * o.sq * squashDepth
  wide = 1.0 + squash
  tall = 1.0 - squash

  body = do
    radialFill g (r * light.x) (r * light.y) (r * light.r) 0.0 0.0 (r * light.reach)
      [ { o: 0.0, c: k.l }, { o: light.middle, c: k.b }, { o: 1.0, c: k.d } ]
    beginPath g
    ellipse g 0.0 0.0 r (r * jelly.height) 0.0
    fill g
    -- the piece being moved gets a white rim
    when o.glow do
      strokeStyle g heldRimColour
      lineWidth g (s * jelly.heldRim)
      stroke g

  -- garbage: two crosses for eyes and a wavy mouth
  crossedFace = do
    for_ [ -eyeSpread, eyeSpread ] \ex ->
      crossLines g (ex * r - r * crossedEye.w) (r * crossedEye.top) (ex * r + r * crossedEye.w) (r * crossedEye.bottom)
    beginPath g
    moveTo g (-r * waver.w) (r * waver.y)
    quadTo g (-r * waver.bend) (r * waver.up) 0.0 (r * waver.y)
    quadTo g (r * waver.bend) (r * waver.down) (r * waver.w) (r * waver.y)
    stroke g

  -- a jelly: eyes that blink, a mouth that says how the board stands, and cheeks
  face = do
    for_ [ -eyeSpread, eyeSpread ] \ex ->
      oval g (ex * r) (eye.y * r) (r * eye.w) (r * if blink then eye.shut else eye.open) 0.0
    let mouth = if o.worried then jelly.frown else jelly.smile
    beginPath g
    arc g 0.0 (r * mouth.y) (r * mouth.r) mouth.from mouth.to
    stroke g
    fillStyle g cheekColour
    for_ [ -cheekSpread, cheekSpread ] \ex ->
      oval g (ex * r) (r * cheek.y) (r * cheek.w) (r * cheek.h) 0.0

-- ---- joined jellies ----

-- Jellies of the same colour that touch and rest become one blob: each is drawn as a
-- rounded square slightly grown (`e`) in the dark tone, then the same shapes again in a
-- vertical gradient (light at the top of the whole blob, dark at the bottom) so the group
-- reads as one lump. Between neighbours a pinched "neck" is drawn (a curve that narrows in
-- the middle), and a hole in a 2x2 corner is filled with a circle. The jellies' faces are
-- drawn separately (`blob`).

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

-- | One jelly's body plus the pinched necks towards linked neighbours.
shape :: Ctx -> Number -> Grid -> Int -> Int -> Number -> Effect Unit
shape g s grid x y e = do
  -- the jelly's own square with round corners
  beginPath g
  roundRect g (left + m - e) (top + m - e) w w (s * bodyShape.round + e)
  fill g
  -- to the right and down (each jelly draws only these two, so that no neck is drawn twice)
  when beside $ neck \along across -> { x: right + along, y: middleY s (toNumber y) + across }
  when below $ neck \along across -> { x: middleX s x + across, y: bottom + along }
  -- four in a square: fill the hole in their middle
  when (beside && below && linked grid (x + 1) y 0 1 && linked grid x (y + 1) 1 0) do
    beginPath g
    arc g right bottom (s * bodyShape.middle + e) 0.0 wholeCircle
    fill g
  where
  beside = linked grid x y 1 0
  below = linked grid x y 0 1
  -- the cell's edges (row 0 is above the top edge of the board)
  left = toNumber x * s
  right = (toNumber x + 1.0) * s
  top = (toNumber y - 1.0) * s
  bottom = toNumber y * s
  m = s * bodyShape.margin
  w = s - 2.0 * (m - e)
  -- the neck that joins two: `half` is half its width at the jellies, `pull` draws the curves in so
  -- that it is waisted in the middle, and it reaches `far` into each. `at` gives the point so far
  -- along the way from one jelly to the other and so far to its side
  half = s * bodyShape.neck + e
  pull = 2.0 * (s * bodyShape.waist + e) - half
  far = s * bodyShape.reach
  neck at = do
    beginPath g
    -- along one side with its waist, over at the far end, and back along the other
    point (moveTo g) (at (-far) (-half))
    curve (at 0.0 (-pull)) (at far (-half))
    point (lineTo g) (at far half)
    curve (at 0.0 pull) (at (-far) half)
    closePath g
    fill g
  point draw p = draw p.x p.y
  curve by to = quadTo g by.x by.y to.x to.y

-- | Which resting jellies can join, and their colours: the joined bodies depend only on this.
pileKey :: Grid -> String
pileKey grid = fromCharArray (map key allCells)
  where
  key i = case joinable grid (colOf i) (rowOf i) of
    Just c -> digit c.c
    Nothing -> '.'

-- | How each resting jelly looks right now: its colour and whether it blinks, and for all of
-- | them whether they worry.
restKey :: Number -> Number -> Grid -> Boolean -> String
restKey s now grid worried = show worried <> fromCharArray (map key allCells)
  where
  key i = case cellIx grid i of
    Just c | resting c -> digit (2 * c.c + if blinkingAt now (middleX s (colOf i)) (middleY s (toNumber (rowOf i))) then 1 else 0)
    _ -> '.'

-- | A small number as one character.
digit :: Int -> Char
digit n = fromMaybe '?' (charAt n "0123456789ABCDEF")

-- | Bodies of joined jellies, with the pinched necks between them.
drawBodies :: Ctx -> Number -> Grid -> Effect Unit
drawBodies g s grid =
  for_ (groupsOf (map colour allCells)) \members -> when (length members > 1) do
    let
      first = fromMaybe 0 (members !! 0)
      k = palette (fromMaybe 0 (map _.c (cellIx grid first)))
      -- the light goes over the whole group, so find its top and bottom
      ys = map (toNumber <<< rowOf) members
      top = (foldl min (toNumber rows) ys - 1.0) * s
      bot = foldl max 0.0 ys * s
      span = bot - top
    fillStyle g k.d
    -- first a little larger in the dark tone, which leaves a rim, then the body on it
    for_ members \i -> shape g s grid (colOf i) (rowOf i) (s * rimShare)
    linearFill g 0.0 top 0.0 bot
      [ { o: 0.0, c: k.l }
      , { o: min lightBand (s * lightBand / span), c: k.b }
      , { o: max darkFrom (1.0 - s * darkBand / span), c: k.b }
      , { o: 1.0, c: k.d }
      ]
    for_ members \i -> shape g s grid (colOf i) (rowOf i) 0.0
  where
  -- only those that can join count
  colour i = maybe (-1) _.c (joinable grid (colOf i) (rowOf i))
