module Distribution where

import           AlternatingList (EvenAList (..), OddAList (..), mapOddPrimary,
                                  mapOddSecondary, reverseOddAlt)
import           Data.List       (foldl')
import           Instruction     (BaseInstruction (..), Condition (..),
                                  Instruction (..), complement)

newtype Density = Density
  { getDensity :: Int
  } deriving (Eq, Num)

type Jump = Int

newtype Distribution = Distribution
  { layOut :: OddAList Density Jump
  -- ^ Densities separated by jumps. Jumps should be in strictly increasing order.
  --   The new density **starts** at the jump.
  }

densityOf :: Int -> Distribution -> Int
densityOf target Distribution {..} = getDensity $ go layOut
  where
    go (density :! Nil) = density
    go (density :! jump :@ subLayout) =
      if jump > target
        then density
        else go subLayout

plainDistribution :: Distribution
plainDistribution = Distribution $ 1 :! Nil

-- | Overlay two distributions with a combining function.
overlayWith :: (Density -> Density -> Density) -> Distribution -> Distribution -> Distribution
overlayWith f distribution1 distribution2 = Distribution $ go (layOut distribution1) (layOut distribution2)
  where
    go (density1 :! Nil) layout2 = mapOddPrimary (f density1) layout2
    go layout1 (density2 :! Nil) = mapOddPrimary (`f` density2) layout1
    go layout1@(density1 :! jump1 :@ subLayout1) layout2@(density2 :! jump2 :@ subLayout2)
      | jump1 == jump2 = f density1 density2 :! jump1 :@ go subLayout1 subLayout2
      | jump1 < jump2 = f density1 density2 :! jump1 :@ go subLayout1 layout2
      | otherwise = f density1 density2 :! jump2 :@ go layout1 subLayout2

-- | Remove jumps that separate two equal densities (and therefore aren't really jumps at all).
collapse :: Distribution -> Distribution
collapse Distribution {..} = Distribution $ go layOut
  where
    go (density :! Nil) = density :! Nil
    go (density :! jump :@ density' :! remaining) =
      if density == density'
        then go (density' :! remaining)
        else density :! jump :@ go (density' :! remaining)

applyBaseInstruction :: Distribution -> BaseInstruction -> Distribution
applyBaseInstruction Distribution {..} Add {..} = Distribution $ mapOddSecondary (+ increment) layOut
applyBaseInstruction Distribution {..} Subtract {..} =
  Distribution $ reverseOddAlt $ mapOddSecondary (subtractFrom + 1 -) layOut

-- | A distribution that represents the condition.
distributionOf :: Condition -> Distribution
distributionOf GreaterThan {..} = Distribution $ 0 :! (threshold + 1) :@ 1 :! Nil
distributionOf SmallerThan {..} = Distribution $ 1 :! threshold :@ 0 :! Nil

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
