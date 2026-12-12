module Main where

import qualified Data.Text   as T
import           Instruction (parseInstruction, performInstructions)
import           ProcessFile (processFile)

main :: IO ()
main =
  processFile $ \text -> do
    let instructions = map parseInstruction $ T.lines text
    print $ performInstructions 2026 instructions
