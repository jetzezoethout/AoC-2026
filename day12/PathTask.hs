module PathTask where

import           Cached        (Cached, runMemoized, withCache)
import           Control.Monad (forM, join)
import           Data.Map      (Map, (!), (\\))
import qualified Data.Map      as M
import           Data.Maybe    (fromJust, isJust, mapMaybe)
import           Direction     (Direction, allDirections)
import           Grid          (atCoordinate, getEdge)
import           MundaneMode   (mundaneStepsNeeded)
import           RecursiveMode (Node (..), RoomId, crossIntoSubRoom,
                                isNodeOnEdge)
import           Room          (Room (..), Rooms)

data PathTask = PathTask
  { roomId         :: RoomId
  , recursionDepth :: Int
  , from           :: Direction
  , to             :: Direction
  } deriving (Eq, Ord, Show)

makePathTask :: RoomId -> Int -> Direction -> Direction -> PathTask
makePathTask roomId recursionDepth from to =
  PathTask {roomId = roomId, recursionDepth = recursionDepth, from = min from to, to = max from to}

stepsNeeded :: Rooms -> PathTask -> Maybe Int
stepsNeeded rooms pathTask = runMemoized $ stepsNeededMemoized rooms pathTask

stepsNeededMemoized :: Rooms -> PathTask -> Cached PathTask (Maybe Int)
stepsNeededMemoized rooms = withCache compute
  where
    compute :: PathTask -> Cached PathTask (Maybe Int)
    compute PathTask {..}
      | recursionDepth == 0 = return $ mundaneStepsNeeded (mundaneMode $ rooms ! roomId) from to
      | otherwise = recurse PathTask {..}
    recurse PathTask {..} = go starts M.empty starts
      where
        Room {..} = rooms ! roomId
        starts = M.fromList $ [(Node {position = position, edge = from}, 0) | position <- getEdge recursiveMode from]
        go :: Map Node Int -> Map Node Int -> Map Node Int -> Cached PathTask (Maybe Int)
        go found frontierCheck frontierExplore =
          case M.lookupMin $ filterKeys (isNodeOnEdge recursiveMode to) frontierCheck of
            Just (_, distance) -> return $ Just distance
            Nothing ->
              if M.null frontierExplore
                then return Nothing
                else do
                  discoveredCheck <- M.fromList . join <$> traverse (uncurry neighbors) (M.toList frontierExplore)
                  let discoveredExplore = M.map (+ 1) $ mapKeysMaybe (crossIntoSubRoom recursiveMode) discoveredCheck
                  go
                    (found `M.union` discoveredCheck `M.union` discoveredExplore)
                    (discoveredCheck \\ found)
                    (discoveredExplore \\ found)
        neighbors Node {..} travelled =
          let otherEdges = filter (/= edge) allDirections
              subRoomId = recursiveMode `atCoordinate` position
              getNeighbor (otherEdge, result) = do
                distance <- result
                return (Node position otherEdge, distance + travelled)
           in mapMaybe getNeighbor . zip otherEdges
                <$> forM otherEdges (stepsNeededMemoized rooms . makePathTask subRoomId (recursionDepth - 1) edge)

filterKeys :: (t -> Bool) -> Map t a -> Map t a
filterKeys p = M.filterWithKey $ \k _ -> p k

mapKeysMaybe :: Ord k2 => (k1 -> Maybe k2) -> Map k1 a -> Map k2 a
mapKeysMaybe f = M.mapKeysMonotonic fromJust . filterKeys isJust . M.mapKeys f
