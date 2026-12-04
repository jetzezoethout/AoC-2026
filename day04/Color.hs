module Color where

import           Data.Maybe (mapMaybe)
import           Data.Text  (Text)
import qualified Data.Text  as T

data Color
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  deriving (Eq, Show)

parseColor :: Char -> Color
parseColor 'r' = Red
parseColor 'o' = Orange
parseColor 'y' = Yellow
parseColor 'g' = Green
parseColor 'b' = Blue
parseColor 'v' = Violet
parseColor _   = error "unknown color"

data BarcodeCharacter
  = Legible Color
  | Illegible
  deriving (Show)

parseBarcodeCharacter :: Char -> BarcodeCharacter
parseBarcodeCharacter '?' = Illegible
parseBarcodeCharacter ch  = Legible $ parseColor ch

getColor :: BarcodeCharacter -> Maybe Color
getColor (Legible color) = Just color
getColor Illegible       = Nothing

type Barcode = [BarcodeCharacter]

parseBarcode :: Text -> Barcode
parseBarcode = map parseBarcodeCharacter . T.unpack

printingCost :: Barcode -> Int
printingCost barcode = go 1
  where
    go numberOfInstructions =
      if all (containsAtMostOneElement . mapMaybe getColor) $ transposedChunksOf numberOfInstructions barcode
        then numberOfInstructions
        else go $ numberOfInstructions + 1

containsAtMostOneElement :: Eq a => [a] -> Bool
containsAtMostOneElement []     = True
containsAtMostOneElement (x:xs) = all (== x) xs

-- | `chunksOf`, but transposed. The result list will contain `chunckLength` lists.
--   The `i`th list contains all elements from the original list at indices that are `i` modulo `chunkLength`.
transposedChunksOf :: Int -> [a] -> [[a]]
transposedChunksOf chunckLength = go
  where
    go xs =
      let (chunk, remainder) = splitAt chunckLength xs
       in if null chunk
            then []
            else zipChunk chunk $ go remainder
    zipChunk [] yss          = yss
    zipChunk xs []           = map (: []) xs
    zipChunk (x:xs) (ys:yss) = (x : ys) : zipChunk xs yss
