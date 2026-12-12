module Range where

import           Data.List   (sort)
import           Data.Maybe  (catMaybes)
import           Instruction (BaseInstruction (..), Condition (..),
                              Instruction (..))

-- | Range with inclusive start and end.
data Range = Range
  { start :: Int
  , end   :: Int
  } deriving (Eq, Ord, Show)

makeRange :: Int -> Int -> Maybe Range
makeRange start end = [Range start end | start <= end]

singleton :: Int -> Range
singleton x = Range {start = x, end = x}

size :: Range -> Int
size Range {..} = end - start + 1

-- | Sort the ranges and merge all overlapping or contiguous ones.
normalize :: [Range] -> [Range]
normalize ranges = go $ sort ranges
  where
    go (r1:r2:remaining) =
      case tryMerge r1 r2 of
        Just merged -> go (merged : remaining)
        Nothing     -> r1 : go (r2 : remaining)
    go rs = rs
    tryMerge r1 r2 =
      if start r2 <= end r1 + 1
        then Just Range {start = start r1, end = max (end r1) (end r2)}
        else Nothing

-- | Restrict the range to (-infty, threshold).
enforceSmallerThan :: Int -> Range -> Maybe Range
enforceSmallerThan threshold Range {..} = makeRange start (min end $ threshold - 1)

-- | Restrict the range to (threshold, infty).
enforceGreaterThan :: Int -> Range -> Maybe Range
enforceGreaterThan threshold Range {..} = makeRange (max start $ threshold + 1) end

basePreImage :: BaseInstruction -> Range -> Range
basePreImage Add {..} Range {..} = Range {start = start - increment, end = end - increment}
basePreImage Subtract {..} Range {..} = Range {start = subtractFrom - end, end = subtractFrom - start}

preImage :: Instruction -> Range -> [Range]
preImage Instruction {..} range =
  case conditionPart of
    Nothing -> [basePreImage baseInstruction range]
    Just condition ->
      let preImageWithConditionApplied =
            case condition of
              GreaterThan {..} -> enforceGreaterThan threshold $ basePreImage baseInstruction range
              SmallerThan {..} -> enforceSmallerThan threshold $ basePreImage baseInstruction range
          preImageWithoutConditionApplied =
            case condition of
              GreaterThan {..} -> enforceSmallerThan (threshold + 1) range
              SmallerThan {..} -> enforceGreaterThan (threshold - 1) range
       in normalize $ catMaybes [preImageWithConditionApplied, preImageWithoutConditionApplied]

reverseEngineer :: Int -> [Instruction] -> [Range]
reverseEngineer target = foldr reverseEngineeringStep [singleton target]
  where
    reverseEngineeringStep instruction ranges = ranges >>= preImage instruction
