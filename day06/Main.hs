module Main where

import           Coordinate  (Coordinate (..))
import           Graph       (buildGraph, parseWires)
import           LightsChart (buildLightsChart, find2026, findMiddle)
import           ProcessFile (processFile)
import           Text.Printf (printf)

main :: IO ()
main =
  processFile $ \text -> do
    let wires = parseWires text
        graph = buildGraph wires
        lightsChart = buildLightsChart graph
        position2026 = find2026 lightsChart
    print $ findMiddle lightsChart
    putStrLn $ printf "%d,%d" (row position2026) (column position2026)
