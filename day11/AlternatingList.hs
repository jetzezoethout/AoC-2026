module AlternatingList where

infixr 9 :!
infixr 9 :@
-- | A list of alternating as and bs, of odd length.
data OddAList a b =
  a :! EvenAList b a
  deriving (Show)

-- | A list of alternating as and bs, of even length.
data EvenAList a b
  = Nil
  | a :@ OddAList b a
  deriving (Show)

biMapOdd :: (a1 -> a2) -> (b1 -> b2) -> OddAList a1 b1 -> OddAList a2 b2
biMapOdd f g (x :! xs) = f x :! biMapEven g f xs

biMapEven :: (a1 -> a2) -> (b1 -> b2) -> EvenAList a1 b1 -> EvenAList a2 b2
biMapEven _ _ Nil       = Nil
biMapEven f g (x :@ xs) = f x :@ biMapOdd g f xs

mapOddPrimary :: (a1 -> a2) -> OddAList a1 b -> OddAList a2 b
mapOddPrimary f = biMapOdd f id

mapOddSecondary :: (b1 -> b2) -> OddAList a b1 -> OddAList a b2
mapOddSecondary = biMapOdd id

reverseOddAlt :: OddAList a b -> OddAList a b
reverseOddAlt = goOdd Nil
  where
    goOdd acc (x :! xs) = goEven (x :! acc) xs
    goEven acc Nil       = acc
    goEven acc (x :@ xs) = goOdd (x :@ acc) xs
