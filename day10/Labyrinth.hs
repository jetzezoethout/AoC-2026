module Labyrinth where

import           Coordinate (Coordinate)
import           Data.Set   ((\\))
import qualified Data.Set   as S
import           Data.Text  (Text)
import           Direction  (allDirections, moveTowards)
import           Grid       (Grid, atCoordinate, coordinatesWhere, parseGrid)

data LabyrinthElement
  = Path
  | Crystal
  | Robot
  | Shelter
  deriving (Eq, Show)

fromChar :: Char -> LabyrinthElement
fromChar '.' = Path
fromChar '#' = Crystal
fromChar '@' = Robot
fromChar 'S' = Shelter
fromChar _   = error "unknown element"

type Labyrinth = Grid LabyrinthElement

parseLabyrinth :: Text -> Labyrinth
parseLabyrinth = parseGrid fromChar

findShelter :: Labyrinth -> Coordinate -> Int
findShelter labyrinth start = go 0 (S.singleton start) (S.singleton start)
  where
    go steps seen frontier =
      if S.null $ S.filter ((== Shelter) . (labyrinth `atCoordinate`)) frontier
        then let discovered =
                   S.fromList
                     [ neigbor
                     | position <- S.toList frontier
                     , neigbor <- map (position `moveTowards`) allDirections
                     , labyrinth `atCoordinate` neigbor /= Crystal
                     ]
              in go (steps + 1) (seen `S.union` discovered) (discovered \\ seen)
        else steps

saveAllRobots :: Labyrinth -> Int
saveAllRobots labyrinth = sum $ map (findShelter labyrinth) $ coordinatesWhere (== Robot) labyrinth
