module Grid where

import           Coordinate  (Coordinate (..))
import           Data.Text   (Text)
import qualified Data.Text   as T
import           Data.Vector (Vector, fromList, (!))

type DefaultArray = Vector Int

data Grid a = Grid
  { height :: Int
  , width  :: Int
  , grid   :: Vector (Vector a)
  } deriving (Show)

instance Functor Grid where
  fmap :: (a -> b) -> Grid a -> Grid b
  fmap f Grid {..} = Grid {height = height, width = width, grid = fmap (fmap f) grid}

fromNestedList :: [[a]] -> Grid a
fromNestedList xxs = Grid {height = length xxs, width = length $ head xxs, grid = fromList $ map fromList xxs}

parseGrid :: (Char -> a) -> Text -> Grid a
parseGrid parser text = fromNestedList $ map (map parser . T.unpack) $ T.lines text

atCoordinate :: Grid a -> Coordinate -> a
Grid {..} `atCoordinate` Coordinate {..} = (grid ! row) ! column

safeAtCoordinate :: Grid a -> Coordinate -> Maybe a
grid `safeAtCoordinate` coordinate = [grid `atCoordinate` coordinate | coordinate `isInside` grid]

isInside :: Coordinate -> Grid a -> Bool
Coordinate {..} `isInside` Grid {..} = 0 <= row && row < height && 0 <= column && column < width

coordinatesWhere :: (a -> Bool) -> Grid a -> [Coordinate]
coordinatesWhere p Grid {..} =
  filter (p . (Grid {..} `atCoordinate`)) [Coordinate {..} | row <- [0 .. height - 1], column <- [0 .. width - 1]]
