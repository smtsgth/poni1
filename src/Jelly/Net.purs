-- | A small neural network: inputs, one tanh hidden layer, one number out.
-- | It is trained by plain gradient descent, one example at a time.
-- |
-- | Weights are stored flat: `w1` is `hid` rows of `inp` numbers (row j = hidden unit j),
-- | `b1` the hidden biases, `w2` one weight per hidden unit, `b2` the output bias. The
-- | answer is `b2 + sum_j w2[j] * tanh(b1[j] + w1[j] . x)`. `toBase64`/`fromBase64` save
-- | and load it as a safetensors file; a different number of hidden units loads as is.
module Jelly.Net (Net, init, forward, train, addChange, widen, toBase64, fromBase64, fromText) where

import Prelude

import Data.Array (concatMap, head, length, mapWithIndex, replicate, slice, zipWith, (!!), (..))
import Data.Foldable (sum)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), split)
import Data.Traversable (traverse)
import FFI.Files as F
import Jelly.Config (weightSpread, errorLimit)
import Jelly.Core (randoms, sure)
import Jelly.Sim (nFeatures)

-- | `inp` inputs, `hid` hidden units and their weights.
type Net = F.Weights

-- | A network with small random weights.
init :: Int -> Int -> Int -> Net
init seed inp hid =
  { inp, hid
  , w1: map (\r -> (r - 0.5) * weightSpread) (randoms seed (inp * hid))
  , b1: replicate hid 0.0
  , w2: map (\r -> (r - 0.5) * weightSpread) (randoms (seed + 1) hid)
  , b2: 0.0
  }

-- | Two lists multiplied item by item and added up.
dot :: Array Number -> Array Number -> Number
dot a b = sum (zipWith (*) a b)

-- | The `i`th number of a list, 0 where there is none.
at :: Array Number -> Int -> Number
at xs i = fromMaybe 0.0 (xs !! i)

-- | Weights of hidden unit j times the inputs, added up.
rowDot :: Net -> Array Number -> Int -> Number
rowDot n x j = go 0 0.0
  where
  base = j * n.inp
  -- the inputs this unit reads: inp of them, but never past x or past its weights in w1. For a
  -- network the loaders keep (inp at most the length of x, which is nFeatures, and inp weights for
  -- each unit: `loadStored`, `fromFile` and `fromBase64` leave out larger ones, and the built-in
  -- brain has nFeatures) the bound is inp, so the sum is the same as before the bound
  limit = min (min n.inp (length x)) (length n.w1 - base)
  go k acc = if k >= limit then acc else go (k + 1) (acc + sure n.w1 (base + k) * sure x k)

-- | What the hidden units answer to the inputs `x`, each between -1 and 1.
hidden :: Net -> Array Number -> Array Number
hidden n x = mapWithIndex (\j b -> tanh (b + rowDot n x j)) n.b1

-- | The bend that every hidden unit's sum goes through: nearly straight around 0, levelling off
-- | at -1 and 1.
tanh :: Number -> Number
tanh z = let e = Number.exp (2.0 * z) in (e - 1.0) / (e + 1.0)

-- | The network's answer for inputs `x`.
forward :: Net -> Array Number -> Number
forward n x = n.b2 + go 0 0.0
  where
  -- same order of additions as summing `hidden` against `w2`, without the intermediate array
  go j acc
    | j >= n.hid = acc
    | otherwise = go (j + 1) (acc + sure n.w2 j * tanh (sure n.b1 j + rowDot n x j))

-- | Apply to `now` the change that training made from `before` to `after`.
-- | Parallel practice games each start from some earlier network; adding their
-- | changes keeps every game's learning.
addChange :: Net -> Net -> Net -> Net
addChange now before after =
  now
    { w1 = plus now.w1 before.w1 after.w1
    , b1 = plus now.b1 before.b1 after.b1
    , w2 = plus now.w2 before.w2 after.w2
    , b2 = now.b2 + (after.b2 - before.b2)
    }
  where
  plus = \n b a -> zipWith (+) n (zipWith (-) a b)

-- | The same network taking `inp` inputs: the new ones start with weight 0, so it
-- | answers just as before until it learns to use them. A network that already
-- | takes that many (or more) is left as it is.
widen :: Int -> Net -> Net
widen inp n
  | inp <= n.inp = n
  | otherwise = n { inp = inp, w1 = concatMap row (0 .. (n.hid - 1)) }
  where
  row j = slice (j * n.inp) ((j + 1) * n.inp) n.w1 <> replicate (inp - n.inp) 0.0

-- | One gradient step of size `lr` towards `target` (the error is limited to ±`errorLimit`).
train :: Number -> Net -> Array Number -> Number -> Net
train lr n x target =
  let
    h = hidden n x
    out = n.b2 + dot n.w2 h
    err = max (-errorLimit) (min errorLimit (out - target))
    -- gradient at each hidden unit's input
    dz = zipWith (\w hj -> err * w * (1.0 - hj * hj)) n.w2 h
  in
    n
      { w1 = mapWithIndex (\i w -> w - lr * sure dz (i / n.inp) * sure x (i `mod` n.inp)) n.w1
      , b1 = zipWith (\b d -> b - lr * d) n.b1 dz
      , w2 = zipWith (\w hj -> w - lr * err * hj) n.w2 h
      , b2 = n.b2 - lr * err
      }

-- | The network as base64 text of a safetensors file, to keep or send.
toBase64 :: Net -> String
toBase64 n = F.brainBase64 { name: "", games: 0, net: n }

-- | Read it back; nothing if the text is not a network, or has more inputs than this game uses.
-- | A size that is not a whole number is refused (`whole`); the sizes here are Ints already, as
-- | the loader checks them, so this only keeps the rule the same as for `fromText`.
fromBase64 :: String -> Maybe Net
fromBase64 s = map _.net (head (F.parseBase64 s) >>= fitting)
  where
  fitting b = if whole (toNumber b.net.inp) && whole (toNumber b.net.hid) && b.net.inp <= nFeatures then Just b else Nothing

-- | Whether a size is a whole number: a finite number that equals its own truncation (`floor`,
-- | which is exact for the sizes here). A fraction, NaN and the infinities are not.
whole :: Number -> Boolean
whole x = Number.isFinite x && Number.floor x == x

-- | The numbers of a network in one line, as earlier versions kept it, and whether its count
-- | matches its sizes as numbers (`exact`). The count is first checked as earlier versions checked
-- | it, as 32-bit integers: there the product and the sums of the sizes wrap around, and `round`
-- | clamps a size too big for an integer, so a text can pass that check only by wrapping. Such a
-- | text is not `exact`, and it gets empty weights: they are read only for an exact text.
fromText :: String -> Maybe { net :: Net, exact :: Boolean }
fromText s = do
  xs <- traverse Number.fromString (split (Pattern ",") s)
  inpN <- xs !! 0
  hidN <- xs !! 1
  -- a size that is not a whole number is refused before any array is built
  if whole inpN && whole hidN then pure unit else Nothing
  let
    -- decided in numbers first: the count matches the sizes exactly, and the sizes fit an Int
    exact = inpN > 0.0 && hidN > 0.0 && inpN <= 2147483647.0 && hidN <= 2147483647.0 &&
      toNumber (length xs) == 2.0 + inpN * hidN + 2.0 * hidN + 1.0
    inp = round inpN
    hid = round hidN
    a = inp * hid
    -- a wrapped count could ask for arrays of any size, so none are built unless it is exact
    weights from len = if exact then map (\k -> at xs (from + k)) (0 .. (len - 1)) else []
  if length xs == 2 + a + hid + hid + 1 && inp > 0 && hid > 0 then
    Just { net: { inp, hid, w1: weights 2 a, b1: weights (2 + a) hid, w2: weights (2 + a + hid) hid, b2: at xs (2 + a + hid + hid) }, exact }
  else Nothing
