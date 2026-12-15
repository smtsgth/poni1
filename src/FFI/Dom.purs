module FFI.Dom where

import Prelude

import Effect (Effect)
import FFI.Canvas (CanvasEl)

foreign import data Element :: Type

type BoardView = { root :: Element, cv :: CanvasEl, nx :: CanvasEl, sc :: Element, gar :: Element, ov :: Element, nm :: Element }

type Pad = { ok :: Boolean, l :: Boolean, r :: Boolean, d :: Boolean, h :: Boolean, rr :: Boolean, rl :: Boolean }

foreign import byId :: String -> Effect Element
foreign import setText :: Element -> String -> Effect Unit
foreign import setHTML :: Element -> String -> Effect Unit
foreign import setHidden :: Element -> Boolean -> Effect Unit
foreign import isHidden :: Element -> Effect Boolean
foreign import setAttr :: Element -> String -> String -> Effect Unit
foreign import setStyle :: Element -> String -> String -> Effect Unit
foreign import getValue :: Element -> Effect String
foreign import setValue :: Element -> String -> Effect Unit
foreign import bodyClass :: String -> Boolean -> Effect Unit
foreign import onClick :: Element -> Effect Unit -> Effect Unit
foreign import onChange :: Element -> (String -> Effect Unit) -> Effect Unit
foreign import onInput :: Element -> (String -> Effect Unit) -> Effect Unit
foreign import onClickData :: Element -> String -> (String -> Effect Unit) -> Effect Unit
foreign import onChangeData :: Element -> String -> (String -> String -> Effect Unit) -> Effect Unit
foreign import setSelectValue :: Element -> String -> String -> String -> Effect Unit
foreign import makeBoard :: Element -> Effect BoardView
foreign import canvasStyle :: CanvasEl -> Number -> Number -> Effect Unit
foreign import canvasSize :: CanvasEl -> Int -> Int -> Effect Unit
foreign import windowSize :: Effect { w :: Number, h :: Number, dpr :: Number }
foreign import onResize :: Effect Unit -> Effect Unit
foreign import animate :: (Number -> Effect Unit) -> Effect Unit
foreign import every :: Int -> Effect Unit -> Effect Unit
foreign import after :: Int -> Effect Unit -> Effect Unit
foreign import storeGet :: String -> String -> Effect String
foreign import storeSet :: String -> String -> Effect Unit
foreign import onKeyDown :: (String -> Boolean -> Effect Boolean) -> Effect Unit
foreign import onKeyUp :: (String -> Effect Unit) -> Effect Unit
foreign import onHold :: Element -> Effect Unit -> Effect Unit -> Effect Unit
foreign import onPointerDown :: CanvasEl -> Effect Boolean -> Effect Unit
foreign import gamepad :: Int -> Effect Pad
foreign import bodyAttr :: String -> String -> Effect Unit
