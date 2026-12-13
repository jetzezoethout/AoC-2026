module MundaneMode where

import           Coordinate (Coordinate)
import           Data.Set   ((\\))
import qualified Data.Set   as S
import           Data.Text  (Text)
import           Direction  (Direction, allDirections, moveTowards)
import           Grid       (Grid, atCoordinate, getEdge, isOnEdge, parseGrid,
                             safeAtCoordinate)

data MundaneElement
  = Wall
  | Empty
  deriving (Eq, Show)

parseMundaneElement :: Char -> MundaneElement
parseMundaneElement '#' = Wall
parseMundaneElement '.' = Empty
parseMundaneElement _   = error "not so mundane after all"

type MundaneMode = Grid MundaneElement

parseMundaneMode :: Text -> MundaneMode
parseMundaneMode = parseGrid parseMundaneElement

neighbors :: MundaneMode -> Coordinate -> [Coordinate]
neighbors mundaneMode coordinate =
  filter ((== Just Empty) . (mundaneMode `safeAtCoordinate`)) $ map (coordinate `moveTowards`) allDirections

mundaneStepsNeeded :: MundaneMode -> Direction -> Direction -> Maybe Int
mundaneStepsNeeded mundaneMode from to = go 0 (S.fromList starts) (S.fromList starts)
  where
    starts = filter ((== Empty) . (mundaneMode `atCoordinate`)) $ getEdge mundaneMode from
    go stepsTaken seen frontier
      | S.null frontier = Nothing
      | not $ S.null $ S.filter (isOnEdge mundaneMode to) frontier = Just stepsTaken
      | otherwise =
        let discovered = S.fromList $ S.toList frontier >>= neighbors mundaneMode
         in go (stepsTaken + 1) (seen `S.union` discovered) (discovered \\ seen)
