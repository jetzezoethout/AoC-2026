module Distribution where

import           AlternatingList (EvenAList (..), OddAList (..), mapOddPrimary,
                                  mapOddSecondary, reverseOddAlt)
import           Data.List       (foldl')
import           Instruction     (BaseInstruction (..), Condition (..),
                                  Instruction (..), complement)

type Density = Int

type Jump = Int

-- | Densities separated by jumps. Jumps should be in strictly increasing order. The new density **starts** at the jump.
type Distribution = OddAList Density Jump

densityOf :: Int -> Distribution -> Int
densityOf target = go
  where
    go (density :! Nil) = density
    go (density :! jump :@ distribution) =
      if jump > target
        then density
        else go distribution

plainDistribution :: Distribution
plainDistribution = 1 :! Nil

-- | Overlay two distributions with a combining function.
overlayWith :: (Int -> Int -> Int) -> Distribution -> Distribution -> Distribution
overlayWith f = go
  where
    go (density1 :! Nil) distribution2 = mapOddPrimary (f density1) distribution2
    go distribution1 (density2 :! Nil) = mapOddPrimary (`f` density2) distribution1
    go distribution1@(density1 :! jump1 :@ subDist1) distribution2@(density2 :! jump2 :@ subDist2)
      | jump1 == jump2 = f density1 density2 :! jump1 :@ go subDist1 subDist2
      | jump1 < jump2 = f density1 density2 :! jump1 :@ go subDist1 distribution2
      | otherwise = f density1 density2 :! jump2 :@ go distribution1 subDist2

-- | Remove jumps that separate two equal densities (and therefore aren't really jumps at all).
collapse :: Distribution -> Distribution
collapse = go
  where
    go (density :! Nil) = density :! Nil
    go (density :! jump :@ density' :! remaining) =
      if density == density'
        then go (density' :! remaining)
        else density :! jump :@ go (density' :! remaining)

applyBaseInstruction :: Distribution -> BaseInstruction -> Distribution
applyBaseInstruction distribution Add {..} = mapOddSecondary (+ increment) distribution
applyBaseInstruction distribution Subtract {..} = reverseOddAlt $ mapOddSecondary (subtractFrom + 1 -) distribution

-- | A distribution that represents the condition.
distributionOf :: Condition -> Distribution
distributionOf GreaterThan {..} = 0 :! (threshold + 1) :@ 1 :! Nil
distributionOf SmallerThan {..} = 1 :! threshold :@ 0 :! Nil

enforceCondition :: Distribution -> Condition -> Distribution
enforceCondition distribution condition = collapse $ overlayWith (*) (distributionOf condition) distribution

applyInstruction :: Distribution -> Instruction -> Distribution
applyInstruction distribution Instruction {..} =
  case conditionPart of
    Nothing -> applyBaseInstruction distribution baseInstruction
    Just condition ->
      overlayWith
        (+)
        (applyBaseInstruction (enforceCondition distribution condition) baseInstruction)
        (enforceCondition distribution (complement condition))

applyInstructions :: [Instruction] -> Distribution
applyInstructions = foldl' applyInstruction plainDistribution
