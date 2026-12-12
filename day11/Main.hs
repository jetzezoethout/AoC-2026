module Main where

import qualified Data.Text   as T
import           Instruction (parseInstruction, performInstructions)
import           ProcessFile (processFile)
import           Range       (reverseEngineer, size)

main :: IO ()
main =
  processFile $ \text -> do
    let instructions = map parseInstruction $ T.lines text
    print $ performInstructions 2026 instructions
    print $ sum $ map size $ reverseEngineer 2026 instructions
