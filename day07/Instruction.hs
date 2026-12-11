module Instruction where

import           Coordinate
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import qualified Data.Set        as S
import           Data.Text       (Text)
import qualified Data.Text       as T
import           LinAlg          (Equation (..), System (..), Vector (..),
                                  Vector2 (..), solve, toScalar)
import           Parsers         (parseInt)

type Location = Text

data Instruction
  = ExactPosition
      { target   :: Location
      , position :: Coordinate
      }
  | RelativeTo
      { target       :: Location
      , base         :: Location
      , displacement :: Coordinate
      }
  | Between
      { target    :: Location
      , endpoint1 :: Location
      , endpoint2 :: Location
      }
  deriving (Show)

parseCoordinate :: Text -> Coordinate
parseCoordinate text =
  let parts = T.splitOn "," text
   in Coordinate {row = parseInt $ head parts, column = parseInt $ parts !! 1}

parseInstruction :: Text -> Instruction
parseInstruction text =
  let parts = T.words text
      target = head parts
   in case tail parts of
        ["is", "at", positionText] ->
          let position = parseCoordinate positionText
           in ExactPosition {..}
        ["is", "between", endpoint1, "and", endpoint2] -> Between {..}
        ["is", displacementText, "from", base] ->
          let displacement = parseCoordinate displacementText
           in RelativeTo {..}
        _ -> error "invalid instruction"

locationsInvolved :: Instruction -> [Location]
locationsInvolved ExactPosition {..} = [target]
locationsInvolved RelativeTo {..}    = [target, base]
locationsInvolved Between {..}       = [target, endpoint1, endpoint2]

toVector :: Coordinate -> Vector2
toVector Coordinate {..} = Vector2 {x = toScalar row, y = toScalar column}

findSolution :: [Instruction] -> Map Location Vector2
findSolution instructions = solution
  where
    allLocations = S.toList $ S.fromList $ instructions >>= locationsInvolved
    buildEquation :: Instruction -> Equation Location Vector2
    buildEquation ExactPosition {..} = Equation {coefficients = M.fromList [(target, 1)], rhs = toVector position}
    buildEquation RelativeTo {..} =
      Equation {coefficients = M.fromList [(target, 1), (base, -1)], rhs = toVector displacement}
    buildEquation Between {..} =
      Equation {coefficients = M.fromList [(target, 2), (endpoint1, -1), (endpoint2, -1)], rhs = zero}
    system = System {variables = allLocations, equations = map buildEquation instructions}
    solution = solve system
