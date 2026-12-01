module Frequency where

import           Data.List (sortOn)
import           Data.Map  (Map)
import qualified Data.Map  as M

buildFrequencyMap :: Ord a => [a] -> Map a Int
buildFrequencyMap = foldr recordElement M.empty
  where
    recordElement x = M.insertWith (+) x 1

-- | Sorts the unique elements in the list by frequency (ascending)
sortByFrequency :: Ord a => [a] -> [a]
sortByFrequency = map fst . sortOn snd . M.toList . buildFrequencyMap
