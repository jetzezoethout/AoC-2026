module Main where

import           Data.Map    ((!))
import           Data.Ratio  (denominator, numerator)
import qualified Data.Text   as T
import           Instruction (findSolution, parseInstruction)
import           LinAlg      (Scalar (..), Vector2 (..))
import           ProcessFile (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let instructions = map parseInstruction $ T.lines text
        solution = findSolution instructions
    putStrLn $ display $ solution ! "SHOVEL"
    putStrLn $ display $ solution ! "X"

toInt :: Scalar -> Int
toInt (Scalar l) =
  if numerator l `mod` denominator l == 0
    then fromInteger $ numerator l `div` denominator l
    else error "Non-integral scalar"

display :: Vector2 -> String
display Vector2 {..} = show (toInt x) <> "," <> show (toInt y)
