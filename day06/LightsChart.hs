module LightsChart where

import           Coordinate (Coordinate (..), addCoordinate, relativeTo)
import           Data.List  (intersect)
import           Data.Map   (Map, (!), (!?))
import qualified Data.Map   as M
import           Data.Maybe (mapMaybe)
import           Data.Tuple (swap)
import           Direction  (Direction (..), moveTowards, moveTowardsBy)
import           Graph      (Graph, LightId)

type LightsChart = Map Coordinate LightId

integralSquare :: Int -> Int
integralSquare = floor @Float . sqrt . fromIntegral

buildLightsChart :: Graph -> LightsChart
buildLightsChart graph = go (Coordinate 0 0) M.empty
  where
    isEdge lightId = length (graph ! lightId) < 4
    size = integralSquare $ M.size graph
    go position acc
      -- All rows filled, we are done.
      | row position == size = acc
      -- Row filled, move to the next row.
      | column position == size = go (moveTowardsBy (position `moveTowards` South) West size) acc
      -- Square to fill: pick a candidate, place it in the square and proceed to the next square.
      | otherwise =
        let next = head $ candidates position acc
         in go (position `moveTowards` East) $ M.insert position next acc
    -- Return a list of all light IDs that could be filled in at `position`, given what we already found in `acc`.
    candidates position acc
      -- The top left corner needs a corner light (4 options).
      | position == Coordinate 0 0 = map fst $ filter ((== 2) . length . snd) $ M.toList graph
      -- The square next to the top left corner needs a neighbor of the corner light (2 options).
      | position == Coordinate 0 1 = graph ! (acc ! Coordinate 0 0)
      -- From now on, everything is fixed.
      -- Top row (0,c): find a neighbor of (0,c-1) that is an edge and not the light at (0,c-2).
      | row position == 0 =
        let probe = position `moveTowards` West
            alreadyFound = acc ! (probe `moveTowards` West)
         in [candidate | candidate <- graph ! (acc ! probe), candidate /= alreadyFound, isEdge candidate]
      -- Left column (r,0): find a neighbor of (r-1,0) that is not at (r-2,0) or (r-1,1).
      -- Note that (r-2,0) might not exist.
      | column position == 0 =
        let probe = position `moveTowards` North
            alreadyAdded = mapMaybe ((acc !?) . (probe `moveTowards`)) [North, East]
         in [candidate | candidate <- graph ! (acc ! probe), candidate `notElem` alreadyAdded]
      -- Other square (r,c): find a common neighbor of (r-1,c) and (r,c-1) that is not at (r-1,c-1).
      | otherwise =
        let probe1 = position `moveTowards` West
            probe2 = position `moveTowards` North
            alreadyAdded = acc ! (probe1 `moveTowards` North)
         in [ candidate
            | candidate <- (graph ! (acc ! probe1)) `intersect` (graph ! (acc ! probe2))
            , candidate /= alreadyAdded
            ]

findMiddle :: LightsChart -> Int
findMiddle lightGrid =
  let size = integralSquare $ M.size lightGrid
   in lightGrid ! Coordinate (size `div` 2) (size `div` 2)

reflectRows :: Coordinate -> Coordinate
reflectRows Coordinate {..} = Coordinate {row = -row, column = column}

rotate90 :: Coordinate -> Coordinate
rotate90 Coordinate {..} = Coordinate {row = column, column = -row}

find2026 :: LightsChart -> Coordinate
find2026 lightsChart = isometry $ lightPositions ! 2026
  where
    target1 = Coordinate 47 30
    target2 = Coordinate 29 59
    target3 = Coordinate 56 35
    targetVec12 = target2 `relativeTo` target1
    targetVec13 = target3 `relativeTo` target1
    lightPositions = M.fromList $ map swap $ M.toList lightsChart
    actual1 = lightPositions ! 1
    actual2 = lightPositions ! 2
    actual3 = lightPositions ! 3
    actualVec12 = actual2 `relativeTo` actual1
    actualVec13 = actual3 `relativeTo` actual1
    -- | First, we find the linear map from the dihedral group that maps the vectors l2 - l1 and l3 - l1 correctly.
    dihedralGroup =
      [ reflection . rotation
      | reflection <- [id, reflectRows]
      , rotation <- [id, rotate90, rotate90 . rotate90, rotate90 . rotate90 . rotate90]
      ]
    yieldsCorrectOrientation transformation =
      transformation actualVec12 == targetVec12 && transformation actualVec13 == targetVec13
    linearMap = head $ filter yieldsCorrectOrientation dihedralGroup
    -- Then, we compute the translation necessary to map l1 correctly.
    translationVector = target1 `relativeTo` linearMap actual1
    -- Together, these yield the desired isometry.
    isometry = addCoordinate translationVector . linearMap
