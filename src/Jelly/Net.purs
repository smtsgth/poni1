-- | Weights are stored flat: `w1` is `hid` rows of `inp` numbers (row j = hidden unit j),
-- | `b1` the hidden biases, `w2` one weight per hidden unit, `b2` the output bias. The
-- | answer is `b2 + sum_j w2[j] * tanh(b1[j] + w1[j] . x)`. `toBase64`/`fromBase64` save
-- | and load it as a safetensors file; a different number of hidden units loads as is.
-- |
-- | A small neural network: inputs, one tanh hidden layer, one number out.
-- | It is trained by plain gradient descent, one example at a time.
module Jelly.Net (Net, init, size, forward, train, gradient, descend, addChange, widen, toBase64, fromBase64, fromText) where

import Prelude

import Data.Array (concatMap, head, replicate, slice, unsafeIndex, length, mapWithIndex, zipWith, (!!), (..))
import Data.Foldable (foldl, sum)
import Data.Int (round)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), split)
import Data.Traversable (traverse)
import FFI.Files as F
import Jelly.Core (randoms)
import Partial.Unsafe (unsafePartial)

-- | `w1` holds `hid` rows of `inp` weights.
type Net = { inp :: Int, hid :: Int, w1 :: Array Number, b1 :: Array Number, w2 :: Array Number, b2 :: Number }

-- | The width of the range the weights start in (centred on 0).
weightSpread :: Number
weightSpread = 0.2

-- | The most one step of training takes the error to be.
errorLimit :: Number
errorLimit = 2.0

-- | A network with small random weights.
init :: Int -> Int -> Int -> Net
init seed inp hid =
  { inp, hid
  , w1: map (\r -> (r - 0.5) * weightSpread) (randoms seed (inp * hid))
  , b1: replicateN hid 0.0
  , w2: map (\r -> (r - 0.5) * weightSpread) (randoms (seed + 1) hid)
  , b2: 0.0
  }
  where
  replicateN n v = map (const v) (0 .. (n - 1))

-- | How many numbers the network is made of.
size :: Net -> Int
size n = n.inp * n.hid + n.hid + n.hid + 1

dot :: Array Number -> Array Number -> Number
dot a b = sum (zipWith (*) a b)

at :: Array Number -> Int -> Number
at xs i = fromMaybe 0.0 (xs !! i)

-- | Weights of hidden unit j times the inputs, added up.
rowDot :: Net -> Array Number -> Int -> Number
rowDot n x j = go 0 0.0
  where
  base = j * n.inp
  -- indexes are in range by construction, so skip the bounds checks
  go k acc = if k >= n.inp then acc else go (k + 1) (acc + unsafePartial (unsafeIndex n.w1 (base + k)) * unsafePartial (unsafeIndex x k))

hidden :: Net -> Array Number -> Array Number
hidden n x = mapWithIndex (\j b -> tanh (b + rowDot n x j)) n.b1

tanh :: Number -> Number
tanh z = let e = Number.exp (2.0 * z) in (e - 1.0) / (e + 1.0)

-- | The network's answer for inputs `x`.
forward :: Net -> Array Number -> Number
forward n x = n.b2 + go 0 0.0
  where
  -- same order of additions as summing `hidden` against `w2`, without the intermediate array
  go j acc
    | j >= n.hid = acc
    | otherwise = go (j + 1) (acc + unsafePartial (unsafeIndex n.w2 j) * tanh (unsafePartial (unsafeIndex n.b1 j) + rowDot n x j))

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
      { w1 = mapWithIndex (\i w -> w - lr * unsafePartial (unsafeIndex dz (i / n.inp)) * unsafePartial (unsafeIndex x (i `mod` n.inp))) n.w1
      , b1 = zipWith (\b d -> b - lr * d) n.b1 dz
      , w2 = zipWith (\w hj -> w - lr * err * hj) n.w2 h
      , b2 = n.b2 - lr * err
      }

-- | How each number of the network should move to change its answer for inputs `x`
-- | by `g` (a gradient of the answer, held in a network-shaped record).
gradient :: Net -> Array Number -> Number -> Net
gradient n x g =
  let
    h = hidden n x
    dz = zipWith (\w hj -> g * w * (1.0 - hj * hj)) n.w2 h
  in
    n
      { w1 = mapWithIndex (\i _ -> unsafePartial (unsafeIndex dz (i / n.inp)) * unsafePartial (unsafeIndex x (i `mod` n.inp))) n.w1
      , b1 = dz
      , w2 = map (_ * g) h
      , b2 = g
      }

-- | One step of size `lr` against the sum of several gradients, all taken at `n`.
descend :: Number -> Net -> Array Net -> Net
descend lr n gs = foldl (\a g -> a
  { w1 = zipWith (\w d -> w - lr * d) a.w1 g.w1
  , b1 = zipWith (\w d -> w - lr * d) a.b1 g.b1
  , w2 = zipWith (\w d -> w - lr * d) a.w2 g.w2
  , b2 = a.b2 - lr * g.b2
  }) n gs

-- | The network as base64 text of a safetensors file, to keep or send.
toBase64 :: Net -> String
toBase64 n = F.brainBase64 { name: "", games: 0, net: n }

fromBase64 :: String -> Maybe Net
fromBase64 s = case head (F.parseBase64 s) of
  Just b -> Just { inp: b.inp, hid: b.hid, w1: b.w1, b1: b.b1, w2: b.w2, b2: b.b2 }
  Nothing -> Nothing

-- | The numbers of a network in one line, as earlier versions kept it.
fromText :: String -> Maybe Net
fromText s = do
  xs <- traverse Number.fromString (split (Pattern ",") s)
  inp <- map round (xs !! 0)
  hid <- map round (xs !! 1)
  let
    a = inp * hid
    part from len = map (\k -> at xs (from + k)) (0 .. (len - 1))
  if length xs == 2 + a + hid + hid + 1 && inp > 0 && hid > 0 then
    Just { inp, hid, w1: part 2 a, b1: part (2 + a) hid, w2: part (2 + a + hid) hid, b2: at xs (2 + a + hid + hid) }
  else Nothing
