{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day08 (
    solution,
    solutionTest,
) where

import AOC.Solution
import Data.List (find, sortBy, sortOn, tails)
import Data.Ord (Down (Down), comparing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

newtype JunctionBoxes = JunctionBoxes [(Integer, Integer, Integer)]

solution :: Solution JunctionBoxes Integer Integer
solution =
    Solution
        { parse = parse
        , part1 = part1 1000
        , part2 = part2
        }

solutionTest :: Solution JunctionBoxes Integer Integer
solutionTest =
    Solution
        { parse = parse
        , part1 = part1 10
        , part2 = const 0 -- TODO need to fix
        }

parse :: Text -> Either Text JunctionBoxes
parse =
    fmap JunctionBoxes
        . traverse (toJunctionBox . T.splitOn ",")
        . T.lines
  where
    toJunctionBox ts = traverse toInt ts >>= toTriple
    toInt = maybe (Left "not an int") Right . readMaybe . T.unpack
    toTriple = \case
        [x, y, z] -> Right (x, y, z)
        _ -> Left "not a triple"

part1 :: Int -> JunctionBoxes -> Integer
part1 n (JunctionBoxes xs) =
    toInteger
        . product
        . take 3
        . sortBy (comparing Data.Ord.Down)
        . map Set.size
        . go []
        . map toPoints
        $ take n ys
  where
    ys =
        sortOn
            (\(Distance _ _ d) -> d)
            [mkDistance a b | (a : rest) <- tails xs, b <- rest]
    go ps [] = ps
    go [] ((p, q) : qs) = go [Set.fromList [p, q]] qs
    go psss@(ps : pss) qss@((p, q) : qs) = case find (overlap ps) qss of
        Nothing -> go (Set.fromList [p, q] : psss) qs
        Just as -> go (insert' as ps : pss) (filter (/= as) qss)
    overlap ps (p, q) = Set.member p ps || Set.member q ps
    insert' (p, q) = Set.insert p . Set.insert q

part2 :: JunctionBoxes -> Integer
part2 (JunctionBoxes xs) = multX . go [] ((0, 0, 0), (0, 0, 0)) $ map toPoints ys
  where
    ys =
        sortOn
            (\(Distance _ _ d) -> d)
            [mkDistance a b | (a : rest) <- tails xs, b <- rest]
    go
        :: [Set.Set (Integer, Integer, Integer)]
        -> ((Integer, Integer, Integer), (Integer, Integer, Integer))
        -> [((Integer, Integer, Integer), (Integer, Integer, Integer))]
        -> ((Integer, Integer, Integer), (Integer, Integer, Integer))
    go _ x [] = x
    go [] _ ((p, q) : qs) = go [Set.fromList [p, q]] (p, q) qs
    go psss@(ps : pss) _ qss@((p, q) : qs) = case find (overlap ps) qss of
        Nothing -> go (Set.fromList [p, q] : psss) (p, q) qs
        Just as -> go (insert' as ps : pss) as (filter (/= as) qss)
    overlap ps (p, q) = Set.member p ps || Set.member q ps
    insert' (p, q) = Set.insert p . Set.insert q
    multX ((x1, _, _), (x2, _, _)) = x1 * x2

data Distance
    = Distance (Integer, Integer, Integer) (Integer, Integer, Integer) Double

mkDistance
    :: (Integer, Integer, Integer) -> (Integer, Integer, Integer) -> Distance
mkDistance as@(a, b, c) xs@(x, y, z) =
    if as <= xs
        then Distance as xs dist
        else Distance xs as dist
  where
    dist = sqrt . fromIntegral $ diffSq a x + diffSq b y + diffSq c z
    diffSq m n = (m - n) ^ (2 :: Integer)

toPoints
    :: Distance -> ((Integer, Integer, Integer), (Integer, Integer, Integer))
toPoints (Distance p q _) = (p, q)
