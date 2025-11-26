module Y2025.Day01 (
    solution,
) where

import AOC.Solution
import Data.Text (Text)

solution :: Solution Text Text Text
solution =
    Solution
        { parse = Right
        , part1 = id
        , part2 = id
        }
