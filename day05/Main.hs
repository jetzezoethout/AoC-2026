module Main where

import           Button      (PushConstraint (..), parseButton, reachableWith)
import qualified Data.Text   as T
import           ProcessFile (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let buttons = map parseButton $ T.words text
    print $ sum $ reachableWith (MaxPushes 3) buttons
    print $ sum $ reachableWith UnlimitedPushes buttons
