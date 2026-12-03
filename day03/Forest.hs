module Forest where

import           Coordinate
import           Data.Text  (Text)
import           Grid       (Grid (height, width), atCoordinate, parseGrid,
                             safeAtCoordinate)

data ForestElement
  = Tree
  | Ground
  deriving (Eq, Show)

parseForestElement :: Char -> ForestElement
parseForestElement '#' = Tree
parseForestElement '.' = Ground
parseForestElement _   = error "unknown forest element"

type Forest = Grid ForestElement

parseForest :: Text -> Forest
parseForest = parseGrid parseForestElement

pairs :: [a] -> [(a, a)]
pairs []     = []
pairs (x:xs) = map (x, ) xs <> pairs xs

countAlignedSquares :: Forest -> Int
countAlignedSquares forest = sum $ map countSquaresForRow [0 .. height forest - 1]
  where
    countSquaresForRow row =
      let treesOnRow =
            [ coordinate
            | column <- [0 .. width forest - 1]
            , let coordinate = Coordinate {row = row, column = column}
            , forest `atCoordinate` coordinate == Tree
            ]
       in length $ filter (uncurry $ canSquareBeCompleted forest) $ pairs treesOnRow

countAllSquares :: Forest -> Int
countAllSquares forest = length (filter (uncurry $ canSquareBeCompleted forest) $ pairs allTrees) `div` 2
  where
    -- With the trees in reading order, every square will be counted exactly twice.
    allTrees =
      [ coordinate
      | row <- [0 .. height forest - 1]
      , column <- [0 .. width forest - 1]
      , let coordinate = Coordinate {row = row, column = column}
      , forest `atCoordinate` coordinate == Tree
      ]

-- | Given that vertex1 and vertex2 are trees, can we complete the square?
canSquareBeCompleted :: Forest -> Coordinate -> Coordinate -> Bool
canSquareBeCompleted forest vertex1 vertex2 =
  let sideVector = vertex2 `relativeTo` vertex1
      sideVectorPerpendicular = Coordinate {row = column sideVector, column = -row sideVector}
      vertex3 = vertex1 `addCoordinate` sideVectorPerpendicular
      vertex4 = vertex2 `addCoordinate` sideVectorPerpendicular
   in forest `safeAtCoordinate` vertex3 == Just Tree && forest `safeAtCoordinate` vertex4 == Just Tree
