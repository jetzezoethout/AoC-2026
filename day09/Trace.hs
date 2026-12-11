module Trace where

import           Data.Set  (Set)
import qualified Data.Set  as S
import           Direction (Direction (..))

data Trace
  = Vertical
  | Horizontal
  | TopLeftCorner
  | TopRightCorner
  | BottomLeftCorner
  | BottomRightCorner
  deriving (Eq, Show, Bounded, Enum)

parseTrace :: Char -> Trace
parseTrace '|' = Vertical
parseTrace '-' = Horizontal
parseTrace 'F' = TopLeftCorner
parseTrace '7' = TopRightCorner
parseTrace 'L' = BottomLeftCorner
parseTrace 'J' = BottomRightCorner
parseTrace _   = error "unknown element"

connectsTo :: Trace -> Set Direction
connectsTo Vertical          = S.fromList [North, South]
connectsTo Horizontal        = S.fromList [East, West]
connectsTo TopLeftCorner     = S.fromList [East, South]
connectsTo TopRightCorner    = S.fromList [South, West]
connectsTo BottomLeftCorner  = S.fromList [North, East]
connectsTo BottomRightCorner = S.fromList [North, West]

findCorrectTrace :: Set Direction -> Maybe Trace
findCorrectTrace connectingDirections =
  [head $ filter ((== connectingDirections) . connectsTo) allTraces | S.size connectingDirections == 2]
  where
    allTraces = [minBound .. maxBound]

baseCost :: Trace -> Int
baseCost Vertical          = 2
baseCost Horizontal        = 3
baseCost TopLeftCorner     = 5
baseCost TopRightCorner    = 7
baseCost BottomLeftCorner  = 11
baseCost BottomRightCorner = 13
