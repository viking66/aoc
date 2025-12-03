{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day03 (
    solution,
) where

import AOC.Solution
import Data.List (singleton)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

solution :: Solution [[Int]] Int Int
solution =
    Solution
        { parse = parse
        , part1 = solve 2
        , part2 = solve 12
        }

parse :: Text -> Either Text [[Int]]
parse =
    maybe (Left "failed to parse input") Right
        . traverse (traverse $ readMaybe . singleton)
        . lines
        . T.unpack

solve :: Int -> [[Int]] -> Int
solve x = sum . map (jolts x 0)
  where
    jolts 0 n _ = n
    jolts c n ns =
        let a = maximum $ take (length ns - (c - 1)) ns
            ns' = drop 1 $ dropWhile (/= a) ns
         in jolts (c - 1) (n * 10 + a) ns'
