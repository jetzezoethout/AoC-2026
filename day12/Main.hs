module Main where

import           Data.Maybe  (fromJust)
import           Direction   (Direction (..))
import           PathTask    (makePathTask, stepsNeeded)
import           ProcessFile (processFile)
import           Room        (parseRooms)

main :: IO ()
main =
  processFile $ \text -> do
    let rooms = parseRooms text
    print $ fromJust $ stepsNeeded rooms $ makePathTask 'T' 9 West East
    putStrLn "Deliver the supplies!"
