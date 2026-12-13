module Room where

import           Data.Map      (Map)
import qualified Data.Map      as M
import           Data.Text     (Text)
import qualified Data.Text     as T
import           MundaneMode   (MundaneMode, parseMundaneMode)
import           RecursiveMode (RecursiveMode, RoomId, parseRecursiveMode)

data Room = Room
  { recursiveMode :: RecursiveMode
  , mundaneMode   :: MundaneMode
  } deriving (Show)

type Rooms = Map RoomId Room

parseRooms :: Text -> Rooms
parseRooms text = M.fromList $ map parseRoom $ T.splitOn "\n\n\n" text
  where
    parseRoom roomTextPart =
      let parts = T.splitOn "\n\n" roomTextPart
       in ( parseRoomId $ head parts
          , Room {recursiveMode = parseRecursiveMode $ parts !! 1, mundaneMode = parseMundaneMode $ parts !! 2})
    parseRoomId roomHeaderLine =
      let parts = T.splitOn "\"" roomHeaderLine
       in T.head $ parts !! 1
