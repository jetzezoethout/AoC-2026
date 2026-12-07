module Instruction where

import           Coordinate
import           Data.Map   (Map, (!))
import qualified Data.Map   as M
import           Data.Text  (Text)
import qualified Data.Text  as T
import           Parsers    (parseInt)

type Location = Text

data Instruction
  = ExactPosition
      { position :: Coordinate
      }
  | RelativeTo
      { location     :: Location
      , displacement :: Coordinate
      }
  | Between
      { location1 :: Location
      , location2 :: Location
      }
  deriving (Show)

parseInstruction :: Text -> Instruction
parseInstruction (T.stripPrefix "is at " -> Just suffix) = ExactPosition {position = parseCoordinate suffix}
parseInstruction (T.stripPrefix "is between " -> Just suffix) =
  let parts = T.splitOn " and " suffix
   in Between {location1 = head $ parts, location2 = parts !! 1}
parseInstruction (T.stripPrefix "is " -> Just suffix) =
  let parts = T.splitOn " from " suffix
   in RelativeTo {location = parts !! 1, displacement = parseCoordinate $ head parts}
parseInstruction _ = error "unrecognized instruction"

parseCoordinate :: Text -> Coordinate
parseCoordinate text =
  let parts = T.splitOn "," text
   in Coordinate {row = parseInt $ head parts, column = parseInt $ parts !! 1}

type TreasureMap = Map Location Instruction

parseTreasureMap :: Text -> TreasureMap
parseTreasureMap text = M.fromList $ map parseInstructionLine $ T.lines text
  where
    parseInstructionLine textLine =
      let (location, instruction) = T.breakOn " " textLine
       in (location, parseInstruction $ T.tail instruction)

midpoint :: Coordinate -> Coordinate -> Coordinate
midpoint coordinate1 coordinate2 =
  Coordinate
    {row = (row coordinate1 + row coordinate2) `div` 2, column = (column coordinate1 + column coordinate2) `div` 2}

find :: TreasureMap -> Location -> Coordinate
find treasureMap = go
  where
    go target =
      case treasureMap ! target of
        ExactPosition {..} -> position
        RelativeTo {..}    -> go location `addCoordinate` displacement
        Between {..}       -> midpoint (go location1) (go location2)
