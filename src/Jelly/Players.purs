-- | Who sits at each board (person or CPU) and which keys they use.
-- |
-- | A `Seat` is a person or a CPU of some level (`Jelly.Config`). It is
-- | saved as a short code ("h", "c0".."c3"). `assignKeys` decides the controls from who the
-- | people are: one person may use every key; two share the keyboard (WASD side and arrow
-- | side); a third and fourth use controllers. The bindings themselves are in `Jelly.Keys`;
-- | the words that describe them are in `Jelly.Text`.
module Jelly.Players
  ( Seat(..)
  , Keys(..)
  , seatCode
  , parseSeat
  , seatChoice
  , parseChoice
  , defaultSeat
  , seatChoices
  , cpuLevel
  , isOrdinary
  , cpuName
  , assignKeys
  , keyAction
  , boardLabel
  , controlsHelp
  , playerName
  ) where

import Prelude

import Data.Array (catMaybes, elem, elemIndex, filter, find, length, mapWithIndex, (:), (..), (!!))
import Data.Foldable (oneOf)
import Data.Int (fromString)
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), split)
import Jelly.Config (neuralLevel, strongLevel, tacticLevel, usualLevel, weakLevel)
import Jelly.Keys (Controls, arrowKeys, loneKeys, wasdKeys)
import Jelly.Logic (Action(..))
import Jelly.Text as T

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

-- | A choice in the seat menus: who sits there, and for an ordinary CPU the kept set of
-- | settings it plays by, if one is chosen ("c2/0").
seatChoice :: Seat -> Maybe Int -> String
seatChoice seat set = seatCode seat <> maybe "" (\k -> "/" <> show k) set

-- | Read such a choice back.
parseChoice :: String -> Maybe { seat :: Seat, set :: Maybe Int }
parseChoice s = case split (Pattern "/") s of
  [ code ] -> { seat: _, set: Nothing } <$> parseSeat code
  [ code, k ] -> { seat: _, set: fromString k } <$> parseSeat code
  _ -> Nothing

-- | The first seat is a person, the others a usual CPU.
defaultSeat :: Int -> Seat
defaultSeat i = if i == 0 then Human else Cpu usualLevel

-- | The CPU strengths offered in the seat menus.
menuLevels :: Array Int
menuLevels = [ weakLevel, usualLevel, strongLevel, neuralLevel, tacticLevel ]

-- | The choices in the seat menus, in order.
seatChoices :: Array { seat :: Seat, label :: String }
seatChoices =
  { seat: Human, label: T.human } : map (\lv -> { seat: Cpu lv, label: T.cpu (cpuName lv) }) menuLevels

-- | CPU strength as boards store it: Nothing for a person.
cpuLevel :: Seat -> Maybe Int
cpuLevel = case _ of
  Human -> Nothing
  Cpu lv -> Just lv

-- | Whether an ordinary CPU sits there, one that plays by the settings of `Jelly.CpuCards`.
isOrdinary :: Seat -> Boolean
isOrdinary = case _ of
  Human -> false
  Cpu lv -> lv <= strongLevel

-- | The name of a CPU level as shown (weak, usual, strong, neural, tactics; the teacher
-- | counts as strong).
cpuName :: Int -> String
cpuName lv
  | lv == weakLevel = T.weakName
  | lv == usualLevel = T.usualName
  | lv == neuralLevel = T.neuralName
  | lv == tacticLevel = T.tacticName
  | otherwise = T.strongName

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

-- | The action a key code means in a set of controls (`Jelly.Keys`).
actionIn :: Controls String -> String -> Maybe Action
actionIn c code
  | elem code c.left = Just ALeft
  | elem code c.right = Just ARight
  | elem code c.down = Just ADown
  | elem code c.turnRight = Just ARotR
  | elem code c.turnLeft = Just ARotL
  | elem code c.drop = Just AHard
  | otherwise = Nothing

-- | The action a key code means for a seat's keys (Nothing when it is not theirs).
keyAction :: Keys -> String -> Maybe Action
keyAction keys code = case keys of
  AllKeys -> oneOf [ actionIn wasdKeys code, actionIn arrowKeys code, actionIn loneKeys code ]
  LeftKeys -> actionIn wasdKeys code
  RightKeys -> actionIn arrowKeys code
  _ -> Nothing

-- | What is written above board `i` of `players`: who plays there (the CPU's name, or Nothing for
-- | a person) and with which keys.
boardLabel :: Int -> Int -> Maybe String -> Keys -> String
boardLabel players i cpu keys = case players, cpu, keys of
  1, Nothing, _ -> T.score
  1, Just name, _ -> T.cpu name
  _, Just name, _ -> T.boardCpu p name
  _, _, LeftKeys -> T.boardWasd p
  _, _, RightKeys -> T.boardArrows p
  _, _, PadKeys k -> T.boardPad p (k + 1)
  _, _, _ -> p
  where
  p = playerName i

-- | The short name of the player at board `i` (from 0).
playerName :: Int -> String
playerName i = T.player (i + 1)

-- | The controls line on the setup screen.
controlsHelp :: Array Seat -> String
controlsHelp seats = case length (filter (_ == Human) seats) of
  0 -> T.helpWatch
  1 -> T.helpAlone
  _ -> T.helpLines (catMaybes (mapWithIndex help (assignKeys seats)))
  where
  help i k = map (T.helpLine (playerName i)) case k of
    LeftKeys -> Just T.helpWasd
    RightKeys -> Just T.helpArrows
    PadKeys n -> Just (T.helpPad (n + 1))
    _ -> Nothing
