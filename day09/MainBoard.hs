module MainBoard where

import           Components  (Components, areInSameComponent, emptyComponents,
                              mergeComponentsOf)
import           Coordinate  (Coordinate (..))
import           Data.List   (foldl')
import           Data.Map    (Map)
import qualified Data.Map    as M
import           Data.Set    (Set)
import           Data.Text   (Text)
import           Direction   (moveTowards)
import           LocatedChar (LocatedChar (..), locateText)
import           Trace       (Trace (..), baseCost, connectsTo, parseTrace)

data BoardElement
  = Damaged
  | Obstruction
  | Intact Trace
  deriving (Eq, Show)

fromChar :: Char -> BoardElement
fromChar '.' = Damaged
fromChar '#' = Obstruction
fromChar ch  = Intact $ parseTrace ch

-- | This data structure keeps track of the board layout, but also of the components that have been created
--   using a disjoint set data structure.
data MainBoard = MainBoard
  { boardMap   :: Map Coordinate BoardElement
  , components :: Components Coordinate
  }

allDamagedCoordinates :: MainBoard -> Set Coordinate
allDamagedCoordinates MainBoard {..} = M.keysSet $ M.filter (== Damaged) boardMap

emptyMainBoard :: MainBoard
emptyMainBoard = MainBoard {boardMap = M.empty, components = emptyComponents}

elementAt :: MainBoard -> Coordinate -> BoardElement
MainBoard {..} `elementAt` coordinate = M.findWithDefault Obstruction coordinate boardMap

areConnected :: MainBoard -> Coordinate -> Coordinate -> Bool
areConnected MainBoard {..} = areInSameComponent components

putOnBoard :: MainBoard -> Coordinate -> BoardElement -> MainBoard
putOnBoard MainBoard {..} coordinate element = MainBoard {boardMap = newBoardMap, components = newComponents}
  where
    newBoardMap = M.insert coordinate element boardMap
    newComponents =
      case element of
        Intact trace ->
          foldr
            (\dir acc -> mergeComponentsOf acc coordinate (coordinate `moveTowards` dir))
            components
            (connectsTo trace)
        _ -> components

parseMainBoard :: Text -> MainBoard
parseMainBoard text = foldl' addElement emptyMainBoard $ locateText text
  where
    addElement acc LocatedChar {..} = putOnBoard acc location $ fromChar char

printingCost :: MainBoard -> Int
printingCost = M.foldlWithKey' countElement 0 . boardMap
  where
    positionFactor Coordinate {..} = 1 + row + 1000 * column
    countElement acc coordinate (Intact trace) = acc + baseCost trace * positionFactor coordinate
    countElement acc _ _ = acc
