module PasswordGenerator where

import           Data.Text (Text)
import qualified Data.Text as T

-- | Given an index in the generated string, return the index of the seed that holds the same character.
traceBackToSeed :: Int -> Int -> Int
traceBackToSeed seedLength = go
  where
    go idx =
      if idx < seedLength
        then idx
        else let iteration = floor (triangularRoot $ idx - seedLength) + 1
                 segmentPosition = idx - seedLength - triangular (iteration - 1)
              in go $ 2 * (iteration - 1) - segmentPosition

-- | Returns the larger root of the equation x * (x+1) / 2 == n
triangularRoot :: Int -> Double
triangularRoot n = sqrt (1 / 4 + 2 * fromIntegral n) - 1 / 2

triangular :: Int -> Int
triangular n = n * (n + 1) `div` 2

generatePassword :: Text -> Int -> Int -> Text
generatePassword seed pwStart pwLength =
  let seedLength = T.length seed
      seedCharacters = T.unpack seed
   in T.pack $ map ((seedCharacters !!) . traceBackToSeed seedLength) [pwStart - 1 .. pwStart + pwLength - 2]
