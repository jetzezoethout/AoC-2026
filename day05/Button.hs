module Button where

import           Data.Char   (digitToInt, intToDigit)
import           Data.IntSet ((\\))
import qualified Data.IntSet as S
import           Data.Text   (Text)
import qualified Data.Text   as T

data Button
  = Append Int
  | MultiplyBy Int
  | DivideBy Int
  | Replace Int Int
  | Octal
  | Backspace
  deriving (Show)

parseButton :: Text -> Button
parseButton text = parseBody $ T.dropEnd 1 $ T.drop 1 text
  where
    parseBody "oct" = Octal
    parseBody "bksp" = Backspace
    parseBody body =
      case T.head body of
        '*' -> MultiplyBy $ digitToInt $ body `T.index` 1
        '/' -> DivideBy $ digitToInt $ body `T.index` 1
        digitChar ->
          if T.length body == 1
            then Append $ digitToInt digitChar
            else Replace (digitToInt digitChar) (digitToInt $ body `T.index` 3)

replace :: Eq a => a -> a -> [a] -> [a]
replace old new = map replaceElem
  where
    replaceElem x =
      if x == old
        then new
        else x

toOctal :: Int -> Int
toOctal = read . map intToDigit . reverse . go
  where
    go 0 = [0]
    go n = (n `mod` 8) : go (n `div` 8)

push :: Button -> Int -> Int
push button displayed =
  let result = tryPush button
   in if result < 10000
        then result
        else displayed
  where
    tryPush (Append digit) = 10 * displayed + digit
    tryPush (MultiplyBy digit) = displayed * digit
    tryPush (DivideBy digit) = displayed `div` digit
    tryPush (Replace old new) = read $ replace (intToDigit old) (intToDigit new) $ show displayed
    tryPush Octal = toOctal displayed
    tryPush Backspace = displayed `div` 10

data PushConstraint
  = MaxPushes Int
  | UnlimitedPushes

usePush :: PushConstraint -> PushConstraint
usePush (MaxPushes maxPushes) = MaxPushes $ maxPushes - 1
usePush UnlimitedPushes       = UnlimitedPushes

mustStopDueTo :: PushConstraint -> Bool
mustStopDueTo (MaxPushes 0) = True
mustStopDueTo _             = False

reachableWith :: PushConstraint -> [Button] -> [Int]
reachableWith constraint buttons = S.toList $ go constraint (S.singleton 0) (S.singleton 0)
  where
    go currentConstraint found frontier =
      if mustStopDueTo currentConstraint || S.null frontier
        then found
        else let discovered = S.fromList [push button displayed | displayed <- S.toList frontier, button <- buttons]
              in go (usePush currentConstraint) (found `S.union` discovered) (discovered \\ found)
