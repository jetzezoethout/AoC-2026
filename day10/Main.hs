module Main where

import qualified Data.Text   as T
import           Labyrinth   (parseLabyrinth, saveAllRobots,
                              saveAllRobotsBroadcast)
import           ProcessFile (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let labyrinths = map parseLabyrinth $ T.splitOn "\n\n" text
    print $ product $ map saveAllRobots labyrinths
    print $ product $ map saveAllRobotsBroadcast labyrinths
