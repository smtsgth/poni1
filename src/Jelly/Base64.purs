-- | Base64 decoding, for the sampled instruments.
module Jelly.Base64 (decode) where

import Prelude

import Control.Monad.ST as ST
import Data.Array (length, (!!))
import Data.Array.ST as STA
import Data.ArrayBuffer.Typed as TA
import Data.ArrayBuffer.Types (ArrayBuffer, Uint8Array)
import Data.Char (toCharCode)
import Data.Maybe (fromMaybe)
import Data.String.CodeUnits (toCharArray)
import Data.UInt as UInt
import Effect (Effect)

b64Value :: Int -> Int
b64Value c
  | c >= 65 && c <= 90 = c - 65
  | c >= 97 && c <= 122 = c - 71
  | c >= 48 && c <= 57 = c + 4
  | c == 43 = 62
  | c == 47 = 63
  | otherwise = -1

-- | Decode base64 text into bytes.
bytes :: String -> Array Int
bytes str = STA.run do
  out <- STA.new
  let codes = map toCharCode (toCharArray str)
  let len = length codes
  ST.for 0 ((len + 3) / 4) \j -> do
    let
      i = j * 4
      at k = fromMaybe (-1) (map b64Value (codes !! (i + k)))
      a = at 0
      b = at 1
      c = at 2
      d = at 3
    when (a >= 0 && b >= 0) do
      void $ STA.push (((a * 4) + (b / 16)) `mod` 256) out
      when (c >= 0) do
        void $ STA.push (((b `mod` 16) * 16 + c / 4) `mod` 256) out
        when (d >= 0) $ void $ STA.push (((c `mod` 4) * 64 + d) `mod` 256) out
  pure out

-- | Decode base64 text into a buffer of bytes.
decode :: String -> Effect ArrayBuffer
decode str = do
  u8 :: Uint8Array <- TA.fromArray (map UInt.fromInt (bytes str))
  pure (TA.buffer u8)
