{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day04 (
    solution,
) where

import AOC.Solution
import Data.List ((!?))
import Data.Text (Text)
import Data.Text qualified as T

data Cell = Empty | Roll
    deriving (Eq, Show)

solution :: Solution [[Cell]] Int Int
solution =
    Solution
        { parse = parse
        , part1 = part1
        , part2 = part2
        }

parse :: Text -> Either Text [[Cell]]
parse = traverse toCells . lines . T.unpack
  where
    toCells = traverse toCell
    toCell = \case
        '.' -> Right Empty
        '@' -> Right Roll
        _ -> Left "invalid cell"

part1 :: [[Cell]] -> Int
part1 = fst . removeRollsIteration

part2 :: [[Cell]] -> Int
part2 cells =
    sum
        . map fst
        . takeWhile ((/= 0) . fst)
        . drop 1
        $ iterate (\(_, cs) -> removeRollsIteration cs) (0, cells)

isRoll :: [[Cell]] -> (Int, Int) -> Bool
isRoll cells (i, j) = (Just Roll ==) $ cells !? i >>= (!? j)

neighbors :: (Int, Int) -> [(Int, Int)]
neighbors (i, j) =
    [ (i + di, j + dj)
    | di <- [-1, 0, 1]
    , dj <- [-1, 0, 1]
    , (di, dj) /= (0, 0)
    ]

countHits :: [[Cell]] -> (Int, Int) -> ((Int, Int), Int)
countHits cells idx = (idx, count)
  where
    count = length . filter id . map (isRoll cells) $ neighbors idx

clearCell :: [[Cell]] -> (Int, Int) -> [[Cell]]
clearCell cells (i, j) =
    case splitAt i cells of
        (beforeCells, targetRow : afterCells) ->
            case splitAt j targetRow of
                (beforeCols, _ : afterCols) ->
                    let updatedRow = beforeCols ++ Empty : afterCols
                     in beforeCells ++ updatedRow : afterCells
                _ -> cells
        _ -> cells

removeRollsIteration :: [[Cell]] -> (Int, [[Cell]])
removeRollsIteration cells = (length removable, foldl' clearCell cells removable)
  where
    removable = map fst . filter ((< 4) . snd) $ map (countHits cells) idxs
    (i, j) = (length cells, length $ headOr cells [])
    idxs = [(a, b) | a <- [0 .. i - 1], b <- [0 .. j - 1], isRoll cells (a, b)]
    headOr [] a = a
    headOr (x : _) _ = x
