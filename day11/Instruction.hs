module Instruction where

import           Data.List (foldl')
import           Data.Text (Text)
import qualified Data.Text as T
import           Parsers   (parseInt)

data BaseInstruction
  = Add
      { increment :: Int
      }
  | Subtract
      { subtractFrom :: Int
      }
  deriving (Show)

parseBaseInstruction :: Text -> BaseInstruction
parseBaseInstruction (T.stripPrefix "acc = acc + " -> Just suffix) = Add {increment = parseInt suffix}
parseBaseInstruction (T.stripPrefix "acc = " -> Just suffix) =
  Subtract {subtractFrom = parseInt $ head $ T.words suffix}
parseBaseInstruction _ = error "invalid base instruction"

performBaseInstruction :: Int -> BaseInstruction -> Int
performBaseInstruction acc Add {..}      = acc + increment
performBaseInstruction acc Subtract {..} = subtractFrom - acc

data Condition
  = GreaterThan
      { threshold :: Int
      }
  | SmallerThan
      { threshold :: Int
      }
  deriving (Show)

parseCondition :: Text -> Condition
parseCondition (T.stripPrefix "acc > " -> Just suffix) = GreaterThan {threshold = parseInt suffix}
parseCondition (T.stripPrefix "acc < " -> Just suffix) = SmallerThan {threshold = parseInt suffix}
parseCondition _ = error "invalid condition"

complement :: Condition -> Condition
complement GreaterThan {..} = SmallerThan {threshold = threshold + 1}
complement SmallerThan {..} = GreaterThan {threshold = threshold - 1}

testCondition :: Int -> Condition -> Bool
testCondition acc (GreaterThan {..}) = acc > threshold
testCondition acc (SmallerThan {..}) = acc < threshold

data Instruction = Instruction
  { baseInstruction :: BaseInstruction
  , conditionPart   :: Maybe Condition
  } deriving (Show)

parseInstruction :: Text -> Instruction
parseInstruction text =
  let parts = T.splitOn " if " text
   in Instruction
        { baseInstruction = parseBaseInstruction $ head parts
        , conditionPart = [parseCondition $ parts !! 1 | length parts > 1]
        }

performInstruction :: Int -> Instruction -> Int
performInstruction acc Instruction {..} =
  if shouldPerform
    then performBaseInstruction acc baseInstruction
    else acc
  where
    shouldPerform = maybe True (testCondition acc) conditionPart

performInstructions :: Int -> [Instruction] -> Int
performInstructions = foldl' performInstruction
