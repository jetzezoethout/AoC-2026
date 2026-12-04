module Main where

import           Color         (parseBarcode, printingCost)
import           Control.Monad (join)
import qualified Data.Text     as T
import           ProcessFile   (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let barcodes = map parseBarcode $ T.lines text
        bigBarcode = join barcodes
    print $ sum $ map printingCost barcodes
    print $ printingCost bigBarcode
