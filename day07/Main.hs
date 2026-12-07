module Main where

import           Coordinate  (Coordinate (..))
import           Instruction (find, parseTreasureMap)
import           ProcessFile (processFile)
import           Solver      (findX)

main :: IO ()
main =
  processFile $ \text -> do
    let treasureMap = parseTreasureMap text
    putStrLn $ displayCoordinate $ find treasureMap "SHOVEL"
    x <- findX text
    putStrLn $ displayCoordinate x

displayCoordinate :: Coordinate -> String
displayCoordinate Coordinate {..} = show row <> "," <> show column
