module Main where

import           Data.Text         (Text)
import qualified Data.Text         as T
import qualified Data.Text.IO      as TIO
import           Parsers           (parseInt)
import           PasswordGenerator (generatePassword)
import           ProcessFile       (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let textLines = T.lines text
        seed = getData $ head textLines
        pwStart = parseInt $ getData $ textLines !! 1
        pwLength = parseInt $ getData $ textLines !! 2
    TIO.putStrLn $ generatePassword seed pwStart pwLength
    TIO.putStrLn $ generatePassword seed (pwStart + 100000000000000) pwLength

getData :: Text -> Text
getData textLine = T.splitOn ": " textLine !! 1
