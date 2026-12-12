module PathData where

import           Direction (Direction, allDirections)

-- | Abstract representation of a path consisting of moves in certain directions.
newtype PathData = PathData
  { movesPerDirection :: [Int]
    -- ^ The moves per each of the four directions. They are in the same order as `allDirections`, but the precise order
    --   does not matter, as long as it's always the same.
  }

fromPath :: [Direction] -> PathData
fromPath path = PathData $ map countDirection allDirections
  where
    countDirection dir = length $ filter (== dir) path

-- The idea of this instance is that we can combine several path datas into a lower bound of the steps needed to
-- perform then simultaneously in broadcast mode. This is used to compute the heuristic.
instance Semigroup PathData where
  (<>) :: PathData -> PathData -> PathData
  data1 <> data2 = PathData $ zipWith max (movesPerDirection data1) (movesPerDirection data2)

instance Monoid PathData where
  mempty :: PathData
  mempty = fromPath []

pathLength :: PathData -> Int
pathLength PathData {..} = sum movesPerDirection
