module Solver where

import           Control.Monad
import           Coordinate    (Coordinate (..))
import           Data.Map      ((!))
import qualified Data.Map      as M
import           Data.Maybe    (fromJust)
import           Data.SBV
import qualified Data.Set      as S
import           Data.Text     (Text)
import qualified Data.Text     as T
import           Instruction   (Instruction (..), Location, parseInstruction)

locationsInvolved :: Instruction -> [Location]
locationsInvolved ExactPosition {} = []
locationsInvolved RelativeTo {..}  = [location]
locationsInvolved Between {..}     = [location1, location2]

parseInstructionLine :: Text -> (Location, Instruction)
parseInstructionLine textLine =
  let (location, instruction) = T.breakOn " " textLine
   in (location, parseInstruction $ T.tail instruction)

makeSystem :: Text -> ConstraintSet
makeSystem text = do
  let parsedLines = map parseInstructionLine $ T.lines text
  let locations =
        S.toList $ S.fromList (map fst parsedLines) `S.union` S.fromList (map snd parsedLines >>= locationsInvolved)
  rowVars <- forM locations $ \location -> sReal $ "r_" <> T.unpack location
  colVars <- forM locations $ \location -> sReal $ "c_" <> T.unpack location
  let rowVarsMap = M.fromList $ zip locations rowVars
      colVarsMap = M.fromList $ zip locations colVars
  forM_ (take 1000 parsedLines) $ \(target, instruction) ->
    case instruction of
      ExactPosition {..} -> do
        constrain $ (rowVarsMap ! target) .== literal (fromIntegral $ row position)
        constrain $ (colVarsMap ! target) .== literal (fromIntegral $ column position)
      RelativeTo {..} -> do
        constrain $ (rowVarsMap ! target) .== (rowVarsMap ! location) + literal (fromIntegral $ row displacement)
        constrain $ (colVarsMap ! target) .== (colVarsMap ! location) + literal (fromIntegral $ column displacement)
      Between {..} -> do
        constrain $ literal 2 * (rowVarsMap ! target) .== (rowVarsMap ! location1) + (rowVarsMap ! location2)
        constrain $ literal 2 * (colVarsMap ! target) .== (colVarsMap ! location1) + (colVarsMap ! location2)

findX :: Text -> IO Coordinate
findX text = do
  result <- sat $ makeSystem text
  let r_X = floor $ read @Double $ show $ fromJust $ getModelValue @SatResult @AlgReal "r_X" result
      c_X = floor $ read @Double $ show $ fromJust $ getModelValue @SatResult @AlgReal "c_X" result
  return $ Coordinate r_X c_X
