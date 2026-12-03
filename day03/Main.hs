module Main where

import           Forest      (countAlignedSquares, countAllSquares, parseForest)
import           ProcessFile (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let forest = parseForest text
    print $ countAlignedSquares forest
    print $ countAllSquares forest
