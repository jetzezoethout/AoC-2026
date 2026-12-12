module Labyrinth where

import           Coordinate   (Coordinate (..))
import           Data.Map     (Map, (!))
import qualified Data.Map     as M
import           Data.Maybe   (fromMaybe, maybeToList)
import           Data.PSQueue (Binding (..))
import qualified Data.PSQueue as Q
import qualified Data.Set     as S
import           Data.Text    (Text)
import           Direction    (Direction, allDirections, moveTowards)
import           Grid         (Grid, atCoordinate, coordinatesWhere, parseGrid)
import           PathData     (PathData, fromPath, pathLength)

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

-- | Build a map of each position to the shortest path to the shelter in that section. Note that this is unambiguous,
--   because the labyrinth contains no cycles.
buildShelterPathDatas :: Labyrinth -> Map Coordinate PathData
buildShelterPathDatas labyrinth = M.map fromPath $ go (M.fromList $ map (, []) shelters) $ map (, []) shelters
  where
    shelters = coordinatesWhere (== Shelter) labyrinth
    -- | We use a DFS because there are not cycles
    go found [] = found
    go found ((position, path):queue) =
      let toEnqueue =
            [ (neighbor, direction : path)
            | direction <- allDirections
            , neighbor <- maybeToList $ tryMove labyrinth position direction
            , neighbor `M.notMember` found
            ]
       in go (found `M.union` M.fromList toEnqueue) $ toEnqueue <> queue

newtype Robots = Robots
  { robotsAt :: [Coordinate]
  } deriving (Eq, Ord)

robots :: Labyrinth -> Robots
robots labyrinth = Robots $ coordinatesWhere (== Robot) labyrinth

saveAllRobots :: Labyrinth -> Int
saveAllRobots labyrinth = sum $ map (pathLength . (shelterDistances !)) robotsAt
  where
    Robots {..} = robots labyrinth
    shelterDistances = buildShelterPathDatas labyrinth

moveRobot :: Labyrinth -> Direction -> Coordinate -> Coordinate
moveRobot labyrinth direction robotPosition = fromMaybe robotPosition (tryMove labyrinth robotPosition direction)

moveRobots :: Labyrinth -> Robots -> Direction -> Robots
moveRobots labyrinth (Robots {..}) direction = Robots $ map (moveRobot labyrinth direction) robotsAt

saveAllRobotsBroadcast :: Labyrinth -> Int
saveAllRobotsBroadcast labyrinth = go S.empty $ Q.singleton initialRobots $ heuristic initialRobots
  where
    shelterDistances = buildShelterPathDatas labyrinth
    heuristic Robots {..} = pathLength $ mconcat $ map (shelterDistances !) robotsAt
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
