{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day02 (
    solution,
) where

import AOC.Solution
import Data.Bool (bool)
import Data.Text (Text, splitOn)
import Data.Text qualified as T
import Text.Read (readMaybe)

solution :: Solution [Range] Int Int
solution =
    Solution
        { parse = parse
        , part1 = part1
        , part2 = part2
        }

data Range = Range Int Int
    deriving (Show)

parse :: Text -> Either Text [Range]
parse = traverse (parseRange . splitOn "-") . splitOn ","
  where
    parseRange :: [Text] -> Either Text Range
    parseRange = \case
        [s, t] ->
            maybe (Left "expected integer") Right $
                Range <$> readMaybe (T.unpack s) <*> readMaybe (T.unpack t)
        _ -> Left "malformed range"

part1 :: [Range] -> Int
part1 = sum . map rangeSum
  where
    rangeSum (Range m n) = sum $ takeWhile (<= n) (dups $ base m)

    base = offset . splitInt . roundToEvenDigits

    offset (m, n) = bool (m + 1) m $ m >= n

    dups n = dupNumber n : dups (n + 1)

    roundToEvenDigits n = bool (floor (10 ^ (digits - 1) :: Double)) n $ even digits
      where
        digits = numDigits n

    numDigits = length . show

    splitInt :: Int -> (Int, Int)
    splitInt n = (n `div` divisor, n `mod` divisor)
      where
        half = numDigits n `div` 2
        divisor = 10 ^ half

    dupNumber n = let s = show n in read (s ++ s)

part2 :: [Range] -> Int
part2 = sum . map rangeSum
  where
    rangeSum (Range m n) = sum $ filter invalid [m .. n]

    invalid m = any (allEq . chunks s) [1 .. length s `div` 2]
      where
        s = show m

    chunks [] _ = []
    chunks xs n =
        let (ys, zs) = splitAt n xs
         in ys : chunks zs n

    allEq [] = True
    allEq (x : ys) = foldl' (\b a -> b && a == x) True ys
