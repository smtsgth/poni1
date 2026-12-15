module FFI.Canvas where

import Prelude

import Effect (Effect)

foreign import data Ctx :: Type
foreign import data CanvasEl :: Type

type Stop = { o :: Number, c :: String }

foreign import getContext :: CanvasEl -> Effect Ctx
foreign import fillStyle :: Ctx -> String -> Effect Unit
foreign import strokeStyle :: Ctx -> String -> Effect Unit
foreign import lineWidth :: Ctx -> Number -> Effect Unit
foreign import roundCaps :: Ctx -> Effect Unit
foreign import globalAlpha :: Ctx -> Number -> Effect Unit
foreign import beginPath :: Ctx -> Effect Unit
foreign import closePath :: Ctx -> Effect Unit
foreign import moveTo :: Ctx -> Number -> Number -> Effect Unit
foreign import lineTo :: Ctx -> Number -> Number -> Effect Unit
foreign import quadTo :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import arc :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import ellipse :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import roundRect :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
foreign import fill :: Ctx -> Effect Unit
foreign import stroke :: Ctx -> Effect Unit
foreign import save :: Ctx -> Effect Unit
foreign import restore :: Ctx -> Effect Unit
foreign import translate :: Ctx -> Number -> Number -> Effect Unit
foreign import scale :: Ctx -> Number -> Number -> Effect Unit
foreign import fillRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import clearRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
foreign import shadow :: Ctx -> String -> Number -> Effect Unit
foreign import linearFill :: Ctx -> Number -> Number -> Number -> Number -> Array Stop -> Effect Unit
foreign import radialFill :: Ctx -> Number -> Number -> Number -> Number -> Number -> Number -> Array Stop -> Effect Unit
foreign import font :: Ctx -> String -> Effect Unit
foreign import fillText :: Ctx -> String -> Number -> Number -> Effect Unit
foreign import strokeText :: Ctx -> String -> Number -> Number -> Effect Unit
foreign import cached :: String -> Int -> Int -> (Ctx -> Effect Unit) -> Ctx -> Effect Unit

circle :: Ctx -> Number -> Number -> Number -> String -> Effect Unit
circle c x y r col = do
  fillStyle c col
  beginPath c
  arc c x y r 0.0 7.0
  fill c
