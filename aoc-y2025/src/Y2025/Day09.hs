{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day09 (
    solution,
) where

import AOC.Solution
import Data.List (tails)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

solution :: Solution [(Int, Int)] Int Int
solution =
    Solution
        { parse = parse
        , part1 = part1
        , part2 = const 0
        }

parse :: Text -> Either Text [(Int, Int)]
parse = traverse (toCoord . T.splitOn ",") . T.lines
  where
    toCoord xs = traverse toInt xs >>= toPair
    toInt = maybe (Left "not an int") Right . readMaybe . T.unpack
    toPair [x, y] = Right (x, y)
    toPair _ = Left "not a pair"

part1 :: [(Int, Int)] -> Int
part1 ps = maximum areas
  where
    areas = [area x y | (x : ys) <- tails ps, y <- ys]
    area (x1, y1) (x2, y2) = (abs (x2 - x1) + 1) * (abs (y2 - y1) + 1)
