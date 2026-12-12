module MainBoard where

import           Control.Monad       (forM, when)
import           Control.Monad.State (State, execState, gets, modify)
import           Coordinate          (Coordinate (..))
import           Data.List           (find)
import           Data.Map            (Map, (!))
import qualified Data.Map            as M
import           Data.Monoid         (First (..))
import           Data.Set            (Set, (\\))
import qualified Data.Set            as S
import           Data.Text           (Text)
import           Direction           (Direction (..), allDirections, invert,
                                      moveTowards)
import           LocatedChar         (LocatedChar (..), locateText)
import           Trace               (Trace (..), baseCost, connectsTo,
                                      findCorrectTrace, parseTrace)

data BoardElement
  = Damaged
  | Obstruction
  | Intact Trace
  deriving (Eq, Show)

fromChar :: Char -> BoardElement
fromChar '.' = Damaged
fromChar '#' = Obstruction
fromChar ch  = Intact $ parseTrace ch

type MainBoard = Map Coordinate BoardElement

parseMainBoard :: Text -> MainBoard
parseMainBoard text = M.fromAscList $ map getElement $ locateText text
  where
    getElement LocatedChar {..} = (location, fromChar char)

data Constraint
  = Connected
  | NotConnected
  | Unknown
  deriving (Eq)

constraintTowards :: BoardElement -> Direction -> Constraint
constraintTowards Damaged _ = Unknown
constraintTowards Obstruction _ = NotConnected
constraintTowards (Intact trace) dir =
  if dir `S.member` connectsTo trace
    then Connected
    else NotConnected

allDirectionsSet :: Set Direction
allDirectionsSet = S.fromList allDirections

data DeductionMode
  = Partial
  | Full

preventCycle :: MainBoard -> Coordinate -> Set Direction -> Maybe Direction
preventCycle mainBoard coordinate connectedDirections = do
  connectedDirection <- getSingleDirection
  let otherEnd = follow coordinate connectedDirection
  find ((== otherEnd) . (coordinate `moveTowards`)) allDirections
  where
    getSingleDirection = [S.findMin connectedDirections | S.size connectedDirections == 1]
    follow current towards =
      let next = current `moveTowards` towards
       in case mainBoard ! next of
            Intact trace ->
              let nextDir = S.findMin $ S.filter (/= invert towards) $ connectsTo trace
               in follow next nextDir
            _ -> next

deduce :: DeductionMode -> MainBoard -> Coordinate -> Maybe Trace
deduce mode mainBoard coordinate =
  case mainBoard ! coordinate of
    Damaged ->
      let probeTowards dir =
            constraintTowards (M.findWithDefault Obstruction (coordinate `moveTowards` dir) mainBoard) (invert dir)
          constraints = M.fromSet probeTowards allDirectionsSet
          mustBeConnected = M.keysSet $ M.filter (== Connected) constraints
          mustNotBeConnectedBecauseBlocked = M.keysSet $ M.filter (== NotConnected) constraints
          mustNotBeConnectedBecauseCycle = maybe S.empty S.singleton (preventCycle mainBoard coordinate mustBeConnected)
          mustNotBeConnected =
            case mode of
              Partial -> mustNotBeConnectedBecauseBlocked
              Full -> mustNotBeConnectedBecauseBlocked `S.union` mustNotBeConnectedBecauseCycle
       in getFirst
            $ First (findCorrectTrace mustBeConnected)
                <> First (findCorrectTrace $ allDirectionsSet \\ mustNotBeConnected)
    _ -> Nothing

repair :: DeductionMode -> MainBoard -> MainBoard
repair mode = execState go
  where
    go = do
      foundAny <- repairRound
      when foundAny go
    repairRound :: State MainBoard Bool
    repairRound = do
      allCoordinates <- gets M.keys
      deduced <-
        forM allCoordinates $ \coordinate -> do
          deducedHere <- gets (flip (deduce mode) coordinate)
          case deducedHere of
            Nothing -> return False
            Just trace -> do
              modify $ M.insert coordinate (Intact trace)
              return True
      return $ or deduced

printingCost :: MainBoard -> Int
printingCost = M.foldlWithKey' countElement 0
  where
    positionFactor Coordinate {..} = 1 + row + 1000 * column
    countElement acc coordinate (Intact trace) = acc + baseCost trace * positionFactor coordinate
    countElement acc _ _ = acc
