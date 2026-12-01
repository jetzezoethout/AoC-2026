module Main where

import qualified Data.Text   as T
import           Frequency   (sortByFrequency)
import           Parsers     (parseInt)
import           ProcessFile (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let containerIds = map parseInt $ T.lines text
        sortedByFrquency = sortByFrequency containerIds
    print $ product $ take 3 $ reverse sortedByFrquency
    print $ product $ take 3 sortedByFrquency
