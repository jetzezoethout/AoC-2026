module Main where

import qualified Data.Text   as T
import           ProcessFile (processFile)
import           Waypoint    (parseWaypoint, programDistance, rearrange)

main :: IO ()
main =
  processFile $ \text -> do
    let program = map parseWaypoint $ T.unpack $ T.strip text
    print $ programDistance program
    print $ programDistance $ rearrange program
