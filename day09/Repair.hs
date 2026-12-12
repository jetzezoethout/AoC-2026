module Repair where

import           Coordinate  (Coordinate)
import qualified Data.Map    as M
import           Data.Monoid (First (..))
import           Data.Set    (Set, (\\))
import qualified Data.Set    as S
import           Direction   (Direction, allDirections, invert, moveTowards)
import           MainBoard   (BoardElement (..), MainBoard,
                              allDamagedCoordinates, areConnected, elementAt,
                              putOnBoard)
import           Trace       (Trace, connectsTo, findCorrectTrace)

data RepairMode
  = Partial
  | Full

data Constraint
  = Connected
  | Blocked
  | CreatesCycle
  | Unknown
  deriving (Eq)

constraintTowards :: MainBoard -> Coordinate -> Direction -> Constraint
constraintTowards mainBoard coordinate direction =
  case mainBoard `elementAt` targetCoordinate of
    Intact trace ->
      if invert direction `S.member` connectsTo trace
        then Connected
        else Blocked
    Damaged ->
      if areConnected mainBoard coordinate targetCoordinate
        then CreatesCycle
        else Unknown
    Obstruction -> Blocked
  where
    targetCoordinate = coordinate `moveTowards` direction

allDirectionsSet :: Set Direction
allDirectionsSet = S.fromList allDirections

deduce :: RepairMode -> MainBoard -> Coordinate -> Maybe Trace
deduce mode mainBoard coordinate =
  case mainBoard `elementAt` coordinate of
    Damaged ->
      let constraints = M.fromSet (constraintTowards mainBoard coordinate) allDirectionsSet
          connectedDirections = M.keysSet $ M.filter (== Connected) constraints
          blockedDirections = M.keysSet $ M.filter (== Blocked) constraints
          cycleCreatingDirections = M.keysSet $ M.filter (== CreatesCycle) constraints
       in getFirst
            $ First (findCorrectTrace connectedDirections)
                <> First (findCorrectTrace $ allDirectionsSet \\ blockedDirections)
                <> case mode of
                     Partial -> mempty
                     -- Extra check: Can we fill in the coordinate given that no cycle must be created?
                     -- We check this *after* the obvious checks, so that the final big cycle is created correctly.
                     Full -> First (findCorrectTrace $ allDirectionsSet \\ blockedDirections \\ cycleCreatingDirections)
    _ -> Nothing

repair :: RepairMode -> MainBoard -> MainBoard
repair mode mainBoard = go mainBoard $ allDamagedCoordinates mainBoard
  where
    go currentBoard toCheck =
      let repairedOnce = repairAll currentBoard toCheck
          stillDamaged = allDamagedCoordinates repairedOnce
       in if S.size toCheck == S.size stillDamaged
            then currentBoard
            else go repairedOnce stillDamaged
    repairAll = S.foldl' repairAt
    repairAt currentBoard coordinate =
      case deduce mode currentBoard coordinate of
        Just trace -> putOnBoard currentBoard coordinate $ Intact trace
        Nothing    -> currentBoard
