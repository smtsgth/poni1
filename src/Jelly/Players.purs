-- | Who sits at each board (person or CPU) and which keys they use.
-- |
-- | A `Seat` is a person or a CPU of some level (`Jelly.Config`). It is
-- | saved as a short code ("h", "c0".."c3"). `assignKeys` decides the controls from who the
-- | people are: one person may use every key; two share the keyboard (WASD side and arrow
-- | side); a third and fourth use controllers.
module Jelly.Players
  ( Seat(..)
  , Keys(..)
  , seatCode
  , parseSeat
  , defaultSeat
  , seatChoices
  , cpuLevel
  , cpuName
  , assignKeys
  , keyAction
  , boardLabel
  , controlsHelp
  , playerName
  ) where

import Prelude

import Data.Array (catMaybes, elemIndex, filter, find, length, mapWithIndex, (:), (..), (!!))
import Data.Foldable (oneOf)
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Jelly.Config (neuralLevel, strongLevel, usualLevel, weakLevel)
import Jelly.Logic (Action(..))

-- | A person, or a CPU of the given level.
data Seat = Human | Cpu Int

derive instance eqSeat :: Eq Seat

-- | How a seat is written in storage and in the setup menu.
seatCode :: Seat -> String
seatCode = case _ of
  Human -> "h"
  Cpu lv -> "c" <> show lv

-- | Read a saved seat code back (Nothing if it is not one of the choices).
parseSeat :: String -> Maybe Seat
parseSeat code = map _.seat (find (\c -> seatCode c.seat == code) seatChoices)

-- | The first seat is a person, the others a usual CPU.
defaultSeat :: Int -> Seat
defaultSeat i = if i == 0 then Human else Cpu usualLevel

-- | The CPU strengths offered in the seat menus.
menuLevels :: Array Int
menuLevels = [ weakLevel, usualLevel, strongLevel, neuralLevel ]

-- | The choices in the seat menus, in order.
seatChoices :: Array { seat :: Seat, label :: String }
seatChoices =
  { seat: Human, label: "にんげん" } : map (\lv -> { seat: Cpu lv, label: "CPU " <> cpuName lv }) menuLevels

-- | CPU strength as boards store it: Nothing for a person.
cpuLevel :: Seat -> Maybe Int
cpuLevel = case _ of
  Human -> Nothing
  Cpu lv -> Just lv

-- | The name of a CPU level as shown (weak, usual, strong, neural; the teacher counts as strong).
cpuName :: Int -> String
cpuName lv
  | lv == weakLevel = "よわい"
  | lv == usualLevel = "ふつう"
  | lv == neuralLevel = "ニューラル"
  | otherwise = "つよい"

-- | Keys for each seat. A lone person may use every key; with several,
-- | the first two share the keyboard and the rest use game controllers.
data Keys = AllKeys | LeftKeys | RightKeys | PadKeys Int | NoKeys

derive instance eqKeys :: Eq Keys

-- | How many people the keyboard serves (WASD and arrows); further ones use controllers.
keyboardPlayers :: Int
keyboardPlayers = 2

-- | The keys of each seat, in seat order (CPUs get none).
assignKeys :: Array Seat -> Array Keys
assignKeys seats = mapWithIndex keysOf seats
  where
  humans = filter (\i -> seats !! i == Just Human) (0 .. (length seats - 1))
  keysOf i _ = case elemIndex i humans of
    Nothing -> NoKeys
    Just k
      | length humans == 1 -> AllKeys
      | k == 0 -> LeftKeys
      | k == 1 -> RightKeys
      | otherwise -> PadKeys (k - keyboardPlayers)

-- | Keys of the left player (WASD): move, soft drop, turn right (W), turn left (Q), hard drop (space).
leftAction :: String -> Maybe Action
leftAction = case _ of
  "KeyA" -> Just ALeft
  "KeyD" -> Just ARight
  "KeyS" -> Just ADown
  "KeyW" -> Just ARotR
  "KeyQ" -> Just ARotL
  "Space" -> Just AHard
  _ -> Nothing

-- | Keys of the right player (arrows): turn left on `.` or `/`, hard drop on Enter.
rightAction :: String -> Maybe Action
rightAction = case _ of
  "ArrowLeft" -> Just ALeft
  "ArrowRight" -> Just ARight
  "ArrowDown" -> Just ADown
  "ArrowUp" -> Just ARotR
  "Period" -> Just ARotL
  "Slash" -> Just ARotL
  "Enter" -> Just AHard
  "NumpadEnter" -> Just AHard
  _ -> Nothing

-- | Extra keys for a lone person: Z turns left, X turns right.
extraAction :: String -> Maybe Action
extraAction = case _ of
  "KeyZ" -> Just ARotL
  "KeyX" -> Just ARotR
  _ -> Nothing

-- | The action a key code means for a seat's keys (Nothing when it is not theirs).
keyAction :: Keys -> String -> Maybe Action
keyAction keys code = case keys of
  AllKeys -> oneOf [ leftAction code, rightAction code, extraAction code ]
  LeftKeys -> leftAction code
  RightKeys -> rightAction code
  _ -> Nothing

-- | Name shown above a board.
boardLabel :: Int -> Int -> Seat -> Keys -> String
boardLabel players i seat keys = case players, seat, keys of
  1, Human, _ -> "スコア"
  1, Cpu lv, _ -> "CPU " <> cpuName lv
  _, Cpu lv, _ -> p <> " CPU " <> cpuName lv
  _, _, LeftKeys -> p <> "（WASD）"
  _, _, RightKeys -> p <> "（矢印）"
  _, _, PadKeys k -> p <> "（パッド" <> show (k + 1) <> "）"
  _, _, _ -> p
  where
  p = playerName i

-- | The short name of the player at board `i` (from 0).
playerName :: Int -> String
playerName i = "P" <> show (i + 1)

-- | The controls line on the setup screen.
controlsHelp :: Array Seat -> String
controlsHelp seats = case length (filter (_ == Human) seats) of
  0 -> "全員CPU：対戦を見て楽しめます"
  1 -> "操作：←→ 移動 ／ ↓ はやく ／ ↑・X 右回転 ／ Z 左回転 ／ スペース 一気に落とす"
  _ -> joinWith "　" (catMaybes (mapWithIndex help (assignKeys seats)))
  where
  help i k = map (\d -> playerName i <> "：" <> d) case k of
    LeftKeys -> Just "A D 移動・S はやく・W Q 回転・スペース 一気"
    RightKeys -> Just "←→ 移動・↓ はやく・↑ . 回転・Enter 一気"
    PadKeys n -> Just ("ゲームパッド" <> show (n + 1))
    _ -> Nothing
