module Main where

import           MainBoard   (parseMainBoard, printingCost, repair)
import           ProcessFile (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let mainBoard = parseMainBoard text
        repairedBoard = repair mainBoard
    print $ printingCost repairedBoard
