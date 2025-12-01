{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day01 (
    solution,
) where

import AOC.Solution
import Data.List (scanl')
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

solution :: Solution [Rotation] Int Int
solution =
    Solution
        { parse = parse
        , part1 = part1
        , part2 = part2
        }

data Rotation = L Int | R Int

parse :: Text -> Either Text [Rotation]
parse =
    maybe (Left "failed to parse") Right
        . traverse toRotation
        . T.lines
  where
    toRotation s = case T.uncons s of
        Just (dir, num) -> parseDir dir <*> readMaybe (T.unpack num)
        Nothing -> Nothing
    parseDir = \case
        'L' -> Just L
        'R' -> Just R
        _ -> Nothing

part1 :: [Rotation] -> Int
part1 = length . filter (== 0) . scanl' step 50
  where
    step pos (L n) = (pos - n) `mod` 100
    step pos (R n) = (pos + n) `mod` 100

part2 :: [Rotation] -> Int
part2 = snd . foldl' step (50, 0)
  where
    step (cur, acc) rot = (advance cur r rot, acc + q + extra)
      where
        (q, r) = dist rot `divMod` 100
        extra = crossesZero cur r rot

    dist (L n) = n
    dist (R n) = n

    advance cur r (R _) = (cur + r) `mod` 100
    advance cur r (L _) = (cur - r) `mod` 100

    crossesZero cur r (R _)
        | r == 0 = 0
        | cur + r >= 100 = 1
        | otherwise = 0
    crossesZero cur r (L _)
        | r == 0 = 0
        | cur > 0 && r >= cur = 1
        | otherwise = 0
