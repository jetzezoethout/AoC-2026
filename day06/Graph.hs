module Graph where

import           Data.List (foldl')
import           Data.Map  (Map)
import qualified Data.Map  as M
import           Data.Text (Text)
import qualified Data.Text as T
import           Parsers   (parseInt)

type LightId = Int

data Wire =
  Wire LightId LightId
  deriving (Show)

parseWires :: Text -> [Wire]
parseWires text = T.lines text >>= parseWiresLine
  where
    parseWiresLine textLine =
      let parts = T.splitOn "-" textLine
       in map (Wire (parseInt $ head parts) . parseInt) (T.splitOn "," $ parts !! 1)

type Graph = Map LightId [LightId]

buildGraph :: [Wire] -> Graph
buildGraph = foldl' addWire M.empty
  where
    addWire acc (Wire l1 l2) = M.insertWith (<>) l1 [l2] $ M.insertWith (<>) l2 [l1] acc
