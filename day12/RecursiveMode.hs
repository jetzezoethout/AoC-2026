module RecursiveMode where

import           Coordinate (Coordinate)
import           Data.Text  (Text)
import           Direction  (Direction, invert, moveTowards)
import           Grid       (Grid (..), isInside, isOnEdge, parseGrid)

type RoomId = Char

type RecursiveMode = Grid RoomId

parseRecursiveMode :: Text -> RecursiveMode
parseRecursiveMode = parseGrid id

data Node = Node
  { position :: Coordinate
  , edge     :: Direction
  } deriving (Eq, Ord, Show)

isNodeOnEdge :: RecursiveMode -> Direction -> Node -> Bool
isNodeOnEdge recursiveMode dir Node {..} = edge == dir && isOnEdge recursiveMode dir position

crossIntoSubRoom :: RecursiveMode -> Node -> Maybe Node
crossIntoSubRoom recursiveMode Node {..} =
  let nextPosition = position `moveTowards` edge
   in [Node {position = nextPosition, edge = invert edge} | nextPosition `isInside` recursiveMode]
