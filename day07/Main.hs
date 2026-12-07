module Main where

import           Coordinate  (Coordinate (..))
import           Instruction (find, parseTreasureMap)
import           ProcessFile (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let treasureMap = parseTreasureMap text
        shovelPosition = find treasureMap "SHOVEL"
    putStrLn $ show (row shovelPosition) <> "," <> show (column shovelPosition)
