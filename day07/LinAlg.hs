{-# LANGUAGE DerivingStrategies #-}

module LinAlg where

import           Data.List  (foldl')
import           Data.Map   (Map, (!))
import qualified Data.Map   as M
import           Data.Ratio ((%))

newtype Scalar =
  Scalar Rational
  deriving newtype (Eq, Ord, Num, Fractional)
  deriving stock (Show)

toScalar :: Integral a => a -> Scalar
toScalar n = Scalar $ fromIntegral n % 1

infixl 6 ^+
infixl 6 ^-
infixl 7 ^*
class Eq v =>
      Vector v
  where
  zero :: v
  (^+) :: v -> v -> v
  (^*) :: Scalar -> v -> v

(^-) :: Vector v => v -> v -> v
x ^- y = x ^+ ((-1) ^* y)

instance Vector Scalar where
  zero :: Scalar
  zero = 0
  (^+) :: Scalar -> Scalar -> Scalar
  l ^+ m = l + m
  (^*) :: Scalar -> Scalar -> Scalar
  l ^* m = l * m

instance (Ord k, Vector v) => Vector (Map k v) where
  zero :: (Ord k, Vector v) => Map k v
  zero = M.empty
  (^+) :: (Ord k, Vector v) => Map k v -> Map k v -> Map k v
  (^+) = M.unionWith (^+)
  (^*) :: (Ord k, Vector v) => Scalar -> Map k v -> Map k v
  l ^* v = M.map (l ^*) v

data Vector2 = Vector2
  { x :: Scalar
  , y :: Scalar
  } deriving (Eq, Show)

instance Vector Vector2 where
  zero :: Vector2
  zero = Vector2 {x = 0, y = 0}
  (^+) :: Vector2 -> Vector2 -> Vector2
  v1 ^+ v2 = Vector2 {x = v1.x + v2.x, y = v1.y + v2.y}
  (^*) :: Scalar -> Vector2 -> Vector2
  l ^* Vector2 {..} = Vector2 {x = l * x, y = l * y}

data Equation var res = Equation
  { coefficients :: Map var Scalar
  , rhs          :: res
  } deriving (Eq, Show)

getCoefficientOf :: Ord var => var -> Equation var res -> Scalar
getCoefficientOf var Equation {..} = M.findWithDefault 0 var coefficients

instance (Ord var, Vector res) => Vector (Equation var res) where
  zero :: (Ord var, Vector res) => Equation var res
  zero = Equation {coefficients = zero, rhs = zero}
  (^+) :: Ord var => Equation var res -> Equation var res -> Equation var res
  equation1 ^+ equation2 =
    Equation {coefficients = coefficients equation1 ^+ coefficients equation2, rhs = rhs equation1 ^+ rhs equation2}
  (^*) :: Ord var => Scalar -> Equation var res -> Equation var res
  l ^* Equation {..} = Equation {coefficients = l ^* coefficients, rhs = l ^* rhs}

data System var res = System
  { variables :: [var]
    -- ^ variables should not contain duplicates
  , equations :: [Equation var res]
  }

-- | Find one solution to the system, if it exists.
solve :: (Ord var, Vector res) => System var res -> Map var res
solve System {..} =
  case variables of
    [] ->
      if any ((/= zero) . rhs) equations
        then error "unsatifiable"
        else M.empty
    (nextVar:remaining) ->
      case pick ((/= 0) . getCoefficientOf nextVar) equations of
        -- This variable is undetermined, so we just say it's zero.
        Nothing -> M.insert nextVar zero $ solve $ System remaining equations
        Just (pivot, remainingEqs) ->
          let normalizedPivot = recip (getCoefficientOf nextVar pivot) ^* pivot
              -- Here we take advantage of the fact that the system is sparse:
              -- only eliminate the variable if it's there in the first place.
              sweep eq =
                if getCoefficientOf nextVar eq == 0
                  then eq
                  else eq ^- (getCoefficientOf nextVar eq ^* normalizedPivot)
              subSolution = solve $ System remaining $ map sweep remainingEqs
              nextVarValue =
                foldl' (^-) (rhs normalizedPivot)
                  $ map (\var -> getCoefficientOf var normalizedPivot ^* subSolution ! var) remaining
           in M.insert nextVar nextVarValue subSolution

pick :: (a -> Bool) -> [a] -> Maybe (a, [a])
pick _ [] = Nothing
pick p (x:xs) =
  if p x
    then Just (x, xs)
    else do
      (needle, rest) <- pick p xs
      return (needle, x : rest)
