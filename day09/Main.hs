module Main where

import           MainBoard   (parseMainBoard, printingCost)
import           ProcessFile (processFile)
import           Repair      (RepairMode (..), repair)

main :: IO ()
main =
  processFile $ \text -> do
    let mainBoard = parseMainBoard text
        partiallyRepairedBoard = repair Partial mainBoard
        fullyRepairedBoard = repair Full partiallyRepairedBoard
    print $ printingCost partiallyRepairedBoard
    print $ printingCost fullyRepairedBoard
