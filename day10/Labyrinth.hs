module Labyrinth where

import           Coordinate   (Coordinate (..))
import           Data.Map     (Map, (!))
import qualified Data.Map     as M
import           Data.Maybe   (fromMaybe, mapMaybe)
import           Data.PSQueue (Binding (..))
import qualified Data.PSQueue as Q
import           Data.Set     ((\\))
import qualified Data.Set     as S
import           Data.Text    (Text)
import           Direction    (Direction, allDirections, moveTowards)
import           Grid         (Grid, atCoordinate, coordinatesWhere, parseGrid)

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

tryMove :: Labyrinth -> Coordinate -> Direction -> Maybe Coordinate
tryMove labyrinth robotPosition direction =
  let candidatePosition = robotPosition `moveTowards` direction
   in [candidatePosition | labyrinth `atCoordinate` candidatePosition /= Crystal]

buildShelterDistances :: Labyrinth -> Map Coordinate Int
buildShelterDistances labyrinth = go 0 (M.fromList $ map (, 0) shelters) (S.fromList shelters)
  where
    shelters = coordinatesWhere (== Shelter) labyrinth
    go steps found frontier =
      if S.null frontier
        then found
        else let discovered =
                   S.fromList
                     [ neigbor
                     | position <- S.toList frontier
                     , neigbor <- mapMaybe (tryMove labyrinth position) allDirections
                     ]
              in go
                   (steps + 1)
                   (found `M.union` M.fromSet (const $ steps + 1) discovered)
                   (discovered \\ M.keysSet found)

newtype Robots = Robots
  { robotsAt :: [Coordinate]
  } deriving (Eq, Ord)

robots :: Labyrinth -> Robots
robots labyrinth = Robots $ coordinatesWhere (== Robot) labyrinth

saveAllRobots :: Labyrinth -> Int
saveAllRobots labyrinth = sum $ map (shelterDistances !) robotsAt
  where
    Robots {..} = robots labyrinth
    shelterDistances = buildShelterDistances labyrinth

moveRobot :: Labyrinth -> Direction -> Coordinate -> Coordinate
moveRobot labyrinth direction robotPosition = fromMaybe robotPosition (tryMove labyrinth robotPosition direction)

moveRobots :: Labyrinth -> Robots -> Direction -> Robots
moveRobots labyrinth (Robots {..}) direction = Robots $ map (moveRobot labyrinth direction) robotsAt

saveAllRobotsBroadcast :: Labyrinth -> Int
saveAllRobotsBroadcast labyrinth = go S.empty $ Q.singleton initialRobots $ heuristic initialRobots
  where
    shelterDistances = buildShelterDistances labyrinth
    heuristic Robots {..} = maximum $ map (shelterDistances !) robotsAt
    initialRobots = Robots $ coordinatesWhere (== Robot) labyrinth
    isGoal Robots {..} = all ((== Shelter) . (labyrinth `atCoordinate`)) robotsAt
    go seen queue =
      case Q.minView queue of
        Nothing -> error "robots died :("
        Just (nextNode :-> minHeuristic, remaining) ->
          if isGoal nextNode
            then minHeuristic
            else let toUpdate = filter (`S.notMember` seen) $ map (moveRobots labyrinth nextNode) allDirections
                     realDistance = minHeuristic - heuristic nextNode
                  in go (S.insert nextNode seen)
                       $ foldr
                           (\neighbor -> Q.insertWith min neighbor $ realDistance + 1 + heuristic neighbor)
                           remaining
                           toUpdate
