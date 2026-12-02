module Waypoint where

import           Data.List (sortOn)
import           Data.Ord  (Down (Down))

data Waypoint
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  deriving (Enum, Show)

parseWaypoint :: Char -> Waypoint
parseWaypoint 'r' = Red
parseWaypoint 'o' = Orange
parseWaypoint 'y' = Yellow
parseWaypoint 'g' = Green
parseWaypoint 'b' = Blue
parseWaypoint 'v' = Violet
parseWaypoint _   = error "unknown waypoint"

distance :: Waypoint -> Waypoint -> Int
distance from to = ((fromEnum to - fromEnum from - 1) `mod` 6) + 1

type Program = [Waypoint]

programDistance :: Program -> Int
programDistance program = sum $ zipWith distance (Red : program) program

-- | Arranges the program in the order: `rvbgyo`.
rearrange :: Program -> Program
rearrange = sortOn (Down . distance Red)
