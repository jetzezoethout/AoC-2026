module Main where

import           MainBoard   (DeductionMode (..), parseMainBoard, printingCost,
                              repair)
import           ProcessFile (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let mainBoard = parseMainBoard text
        partiallyRepairedBoard = repair Partial mainBoard
        fullyRepairedBoard = repair Full partiallyRepairedBoard
    print $ printingCost partiallyRepairedBoard
    print $ printingCost fullyRepairedBoard
