-- | The pictures for the page's background, and how they are painted. The pictures are data
-- | (`data/paintings.json`): lines of text, each one step of the drawing, so that one
-- | description fits any window. `Jelly.Backgrounds` puts them on the page.
-- |
-- | A line is a word and what it needs, with spaces between:
-- |
-- |   * `sky c c ...`           the whole picture, from the first colour at the top to the last
-- |   * `rect x y width height c`, `disc x y radius c`
-- |   * `begin`                 starts an outline, made of `move x y`, `line x y`,
-- |                             `curve pullx pully x y`, `arc x y radius from to` (radians),
-- |                             `ellipse x y rx ry`, `box x y width height corner` and `close`
-- |   * `fill c`, `stroke width c round` (or `flat` line ends)   paint that outline
-- |   * `let name value`        gives a value a name, also one that has it already
-- |   * `for name from to` ... `end`   does the lines between for each whole number
-- |   * `random seed count`     the numbers that `r(0)`, `r(1)` ... stand for from then on: the
-- |                             same ones every time, from 0 to 1
-- |   * the name of a piece and what it `takes`: a drawing that pictures share
-- |
-- | A value is a colour (`#fff`, `rgba(255,255,255,.5)`) or a sum without spaces in it, of
-- | numbers and names with `+ - * / ( )`, `sin`, `cos`, `floor`, `r`, and `pick(n,a,b,...)`,
-- | which takes a, b, ... by turns as n goes up. The names there from the start are the
-- | picture's width `w` and height `h` and the unit of size `s`.
-- |
-- | A line that cannot be read stops the painting with an error that shows it;
-- | `scripts/check-paintings.mjs` paints every picture before a build to find those.
module Jelly.Paintings (Piece, Painting, pictures, paint) where

import Prelude

import Data.Array (drop, elem, filter, foldl, length, mapWithIndex, range, zip, (!!))
import Data.Array.NonEmpty as NE
import Data.Foldable (for_, traverse_)
import Data.Int (floor, toNumber)
import Data.Int as Int
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (cos, fromString, sin)
import Data.Number as Number
import Data.String (Pattern(..), joinWith, split, take)
import Data.String.Regex (Regex, match)
import Data.String.Regex.Flags (global)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (sequence, traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Jelly.Core (randoms)
import Jelly.Gfx (Ctx, arc, beginPath, circle, closePath, ellipse, fill, fillRect, fillStyle, flatCaps, lineTo, lineWidth, linearFill, moveTo, quadTo, roundCaps, roundRect, stroke, strokeStyle)

-- | A drawing that pictures share: `takes` names the values that follow its name in a line.
type Piece = { name :: String, about :: String, takes :: Array String, draw :: Array String }

-- | A picture: its name in the menu, what it shows, and its lines.
type Painting = { name :: String, about :: String, draw :: Array String }

-- | The drawings that pictures share.
foreign import pieces :: Array Piece

-- | In the order of the menu.
foreign import pictures :: Array Painting

-- | Paint a picture at a width, height and unit of size.
paint :: Painting -> Ctx -> Number -> Number -> Number -> Effect Unit
paint p g w h s = do
  drawings <- traverse (\x -> Tuple x.name <<< { takes: x.takes, steps: _ } <$> stepsOf x.draw) pieces
  steps <- stepsOf p.draw
  let page = M.fromFoldable [ Tuple "w" (Size w), Tuple "h" (Size h), Tuple "s" (Size s) ]
  run { g, h, w, page, drawings: M.fromFoldable drawings } page steps

-- ---- values ----

-- | What a value in a line works out to: a number or a colour.
data Value = Size Number | Colour String

-- | A value as it is written, before the names in it are known.
data Expr
  -- | A number or a colour that stands there itself.
  = Plain Value
  -- | Something named by `let`, `for`, a piece's `takes` or the page.
  | Name String
  -- | Two values with `+`, `-`, `*` or `/` between them.
  | Sum String Expr Expr
  -- | A function with the values in its brackets, such as `sin(k)`.
  | Call String (Array Expr)

-- | The parts of a value: colours, numbers, names and signs.
partsOf :: Regex
partsOf = unsafeRegex "rgba\\([^)]*\\)|#[0-9a-f]+|[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+|[a-z]+|[-+*/(),]" global

-- | Read a value; nothing if it is not written as one.
exprOf :: String -> Maybe Expr
exprOf text = do
  -- cut into parts; if they do not make up the whole text, it has something that is no part
  parts <- match partsOf text >>= (NE.toArray >>> sequence)
  if joinWith "" parts /= text then Nothing
  else do
    all <- sumFrom parts 0
    if all.at == length parts then Just all.e else Nothing

-- | What has been read from the parts and where to read on; nothing where it makes no sense.
type Read = Maybe { e :: Expr, at :: Int }

-- | Terms joined by + and -, factors joined by * and /, both from the left.
sumFrom :: Array String -> Int -> Read
sumFrom ps at = joined ps [ "+", "-" ] (joined ps [ "*", "/" ] (factorFrom ps)) at

-- | Things read by `next` with any of `signs` between them, worked out from the left: 8-3-1 is
-- | (8-3)-1.
joined :: Array String -> Array String -> (Int -> Read) -> Int -> Read
joined ps signs next at = next at >>= more
  where
  more l = case ps !! l.at of
    Just sign | sign `elem` signs -> do
      r <- next (l.at + 1)
      more { e: Sum sign l.e r.e, at: r.at }
    _ -> Just l

-- | One thing by itself: a sign before a value, brackets, a colour, a number, a call or a name.
factorFrom :: Array String -> Int -> Read
factorFrom ps at = ps !! at >>= case _ of
  -- minus something is nought minus it
  "-" -> do
    x <- factorFrom ps (at + 1)
    Just { e: Sum "-" (Plain (Size 0.0)) x.e, at: x.at }
  -- a sum in brackets, which must close
  "(" -> do
    x <- sumFrom ps (at + 1)
    if ps !! x.at == Just ")" then Just { e: x.e, at: x.at + 1 } else Nothing
  part
    -- a colour, a number, a call with its values, or else a name
    | take 1 part == "#" || take 5 part == "rgba(" -> Just { e: Plain (Colour part), at: at + 1 }
    | Just n <- fromString part -> Just { e: Plain (Size n), at: at + 1 }
    | match partsName part == Nothing -> Nothing
    | ps !! (at + 1) == Just "(" -> argsFrom ps (at + 2) [] <#> \x -> { e: Call part x.es, at: x.at }
    | otherwise -> Just { e: Name part, at: at + 1 }

-- | What a name looks like: small letters only.
partsName :: Regex
partsName = unsafeRegex "^[a-z]+$" mempty

-- | The values between a call's brackets.
argsFrom :: Array String -> Int -> Array Expr -> Maybe { es :: Array Expr, at :: Int }
argsFrom ps at es = do
  x <- sumFrom ps at
  let es' = es <> [ x.e ]
  case ps !! x.at of
    Just "," -> argsFrom ps (x.at + 1) es'
    Just ")" -> Just { es: es', at: x.at + 1 }
    _ -> Nothing

-- | The names that can be used in a line, with their values.
type Names = M.Map String Value

-- | Work out a value; nothing if a name in it is unknown or a colour is reckoned with.
value :: Names -> Array Number -> Expr -> Maybe Value
value names rs = go
  where
  go = case _ of
    Plain v -> Just v
    -- the names are looked up only now, as they change from step to step
    Name n -> M.lookup n names
    Sum sign a b -> do
      x <- size a
      y <- size b
      Just $ Size case sign of
        "+" -> x + y
        "-" -> x - y
        "*" -> x * y
        _ -> x / y
    -- angles are in radians, as on the canvas
    Call "sin" [ a ] -> Size <<< sin <$> size a
    Call "cos" [ a ] -> Size <<< cos <$> size a
    Call "floor" [ a ] -> Size <<< Number.floor <$> size a
    -- the k-th of the numbers of the last "random" line
    Call "r" [ a ] -> (\k -> Size (fromMaybe 0.5 (rs !! floor k))) <$> size a
    -- the first says which of the others, going round if it is past the last
    Call "pick" es -> do
      n <- es !! 0 >>= size
      es !! (1 + floor n `Int.rem` max 1 (length es - 1)) >>= go
    Call _ _ -> Nothing
  -- where only a number makes sense
  size e = go e >>= case _ of
    Size n -> Just n
    Colour _ -> Nothing

-- ---- lines ----

-- | One line, and for a `for` the lines up to its `end`.
data Step = Step { line :: String, word :: String, args :: Array Expr, inside :: Array Step }

-- | An error that shows the line it is about.
unreadable :: forall a. String -> Effect a
unreadable line = throw ("Jelly.Paintings: cannot read \"" <> line <> "\"")

-- | Read the lines of a picture or piece into steps, each `for` with the lines inside it.
stepsOf :: Array String -> Effect (Array Step)
stepsOf ls = do
  all <- block 0 []
  if all.at == length ls then pure all.steps else unreadable "end without for"
  where
  -- the steps from line `at` up to an `end` or the last line
  block at steps = case ls !! at of
    Nothing -> pure { steps, at }
    Just line -> case filter (_ /= "") (split (Pattern " ") line) of
      -- (left unread, so that the `for` can see that it is there)
      [ "end" ] -> pure { steps, at }
      ws -> do
        -- the first word says what to do, the others are values; a `for` takes the lines up to its
        -- `end` in, and reading goes on after that
        args <- maybe (unreadable line) pure (traverse exprOf (drop 1 ws))
        let word = fromMaybe "" (ws !! 0)
        inside <- if word == "for" then block (at + 1) [] else pure { steps: [], at }
        when (word == "for" && inside.at == length ls) (unreadable (line <> " (no end)"))
        block (inside.at + 1) (steps <> [ Step { line, word, args, inside: inside.steps } ])

-- | What every step of a painting can use: where to paint, its size, the names there from the
-- | start and the pieces.
type Paper =
  { g :: Ctx, w :: Number, h :: Number, page :: Names
  , drawings :: M.Map String { takes :: Array String, steps :: Array Step }
  }

-- | Do the steps of a picture or a piece, which has names and random numbers of its own.
run :: Paper -> Names -> Array Step -> Effect Unit
run paper start steps = do
  names <- Ref.new start
  rs <- Ref.new []
  traverse_ (step paper names rs) steps

-- | Do one step. `names` and `rs` (the numbers of the last `random`) belong to the picture or
-- | piece it is in.
step :: Paper -> Ref Names -> Ref (Array Number) -> Step -> Effect Unit
step paper@{ g, w, h } names rs (Step { line, word, args, inside }) = case word, args of
  -- lines that name something are done here, as a name is not a value yet
  "let", [ Name n, e ] -> valueOf e >>= name n
  -- the lines inside, once for each whole number; none if the first is past the last
  "for", [ Name n, a, b ] -> valuesOf [ a, b ] >>= case _ of
    [ Size from, Size to ] | from <= to -> for_ (range (floor from) (floor to)) \k -> do
      name n (Size (toNumber k))
      traverse_ (step paper names rs) inside
    _ -> bad
  "stroke", [ width, ink, Name ends ] | ends == "round" || ends == "flat" -> valuesOf [ width, ink ] >>= case _ of
    [ Size d, Colour c ] -> do
      if ends == "round" then roundCaps g else flatCaps g
      lineWidth g d
      strokeStyle g c
      stroke g
    _ -> bad
  -- every other line only has values
  _, _ -> valuesOf args >>= draw
  where
  bad :: forall a. Effect a
  bad = unreadable line
  name n v = Ref.modify_ (M.insert n v) names
  valueOf e = do
    ns <- Ref.read names
    numbers <- Ref.read rs
    maybe bad pure (value ns numbers e)
  valuesOf = traverse valueOf
  draw vs = case word, vs of
    -- the whole picture, from the first colour at the top to the last at the bottom
    "sky", _ | Just cs <- traverse colour vs, length cs > 1 -> do
      linearFill g 0.0 0.0 0.0 h (mapWithIndex (\i c -> { o: toNumber i / toNumber (length cs - 1), c }) cs)
      fillRect g 0.0 0.0 w h
    -- a filled shape by itself
    "rect", [ Size x, Size y, Size rw, Size rh, Colour c ] -> fillStyle g c *> fillRect g x y rw rh
    "disc", [ Size x, Size y, Size d, Colour c ] -> circle g x y d c
    -- an outline, drawn point by point, then filled (or stroked, see above)
    "begin", [] -> beginPath g
    "move", [ Size x, Size y ] -> moveTo g x y
    "line", [ Size x, Size y ] -> lineTo g x y
    "curve", [ Size px, Size py, Size x, Size y ] -> quadTo g px py x y
    "arc", [ Size x, Size y, Size d, Size from, Size to ] -> arc g x y d from to
    "ellipse", [ Size x, Size y, Size rx, Size ry ] -> ellipse g x y rx ry 0.0
    "box", [ Size x, Size y, Size bw, Size bh, Size corner ] -> roundRect g x y bw bh corner
    "close", [] -> closePath g
    "fill", [ Colour c ] -> fillStyle g c *> fill g
    -- numbers from a seed, so that the picture is the same each time
    "random", [ Size seed, Size count ] -> Ref.write (randoms (floor seed) (floor count)) rs
    -- not a word of the language, so a piece: do its lines with what it takes, beside the
    -- page's own names (w, h, s) but none of the picture's
    _, _ -> case M.lookup word paper.drawings of
      Just d | length d.takes == length vs ->
        run paper (foldl (\ns (Tuple n v) -> M.insert n v ns) paper.page (zip d.takes vs)) d.steps
      _ -> bad
  colour = case _ of
    Colour c -> Just c
    Size _ -> Nothing
