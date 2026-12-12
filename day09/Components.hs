module Components where

import           Data.Map (Map, (!?))
import qualified Data.Map as M

data NodeLabel a
  = Pointer a
  | Size Int

-- | A disjoint set data structure. Elements can be added dynamically, i.e. a node does not have to be known in order to
--   connect it.
newtype Components a = Components
  { labelling :: Map a (NodeLabel a)
  }

emptyComponents :: Components a
emptyComponents = Components M.empty

getRootAndSize :: Ord a => Components a -> a -> (a, Int)
getRootAndSize Components {..} = go
  where
    go node =
      case labelling !? node of
        Just (Pointer next) -> go next
        Just (Size size)    -> (node, size)
        Nothing             -> (node, 1)

mergeComponentsOf :: Ord a => Components a -> a -> a -> Components a
mergeComponentsOf Components {..} node1 node2
  | root1 == root2 = Components {..}
  | size1 < size2 = Components {labelling = M.insert root1 (Pointer root2) $ M.insert root2 (Size mergedSize) labelling}
  | otherwise = Components {labelling = M.insert root2 (Pointer root1) $ M.insert root1 (Size mergedSize) labelling}
  where
    (root1, size1) = getRootAndSize Components {..} node1
    (root2, size2) = getRootAndSize Components {..} node2
    mergedSize = size1 + size2

areInSameComponent :: Ord a => Components a -> a -> a -> Bool
areInSameComponent components node1 node2 = root1 == root2
  where
    (root1, _) = getRootAndSize components node1
    (root2, _) = getRootAndSize components node2
