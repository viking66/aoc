{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day05 (
    solution,
) where

import AOC.Solution
import Control.Monad (void)
import Data.Bifunctor (first)
import Data.List (find, sort)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Text.Megaparsec (
    Parsec,
    eof,
    errorBundlePretty,
    runParser,
    some,
    (<|>),
 )
import Text.Megaparsec.Char (char, eol)
import Text.Megaparsec.Char.Lexer qualified as L

data Input = Input [Range] [Int]
    deriving (Show, Eq)

data Range = Range Int Int
    deriving (Show, Eq, Ord)

solution :: Solution Input Int Int
solution =
    Solution
        { parse = parse
        , part1 = part1
        , part2 = part2
        }

type Parser = Parsec Void Text

parse :: Text -> Either Text Input
parse =
    first (T.pack . errorBundlePretty)
        . runParser (pInput <* eof) "input"

pInput :: Parser Input
pInput = do
    rs <- some (pRange <* lineEnd)
    lineEnd
    ids <- some (L.decimal <* (lineEnd <|> eof))
    pure (Input (mergeRanges rs) ids)
  where
    lineEnd = void eol

mergeRanges :: [Range] -> [Range]
mergeRanges = \case
    [] -> []
    (x : xs) -> case extract (overlap x) xs of
        Nothing -> x : mergeRanges xs
        Just (y, ys) -> mergeRanges (merge x y : ys)
  where
    extract f xs = (\x -> (x, filter (/= x) xs)) <$> find f xs
    overlap (Range x y) (Range x' y') =
        (x <= x' && x' <= y)
            || (x' <= x && x <= y')
    merge (Range x y) (Range x' y') = Range (min x x') (max y y')

pRange :: Parser Range
pRange = do
    lo <- L.decimal
    _ <- char '-'
    Range lo <$> L.decimal

part1 :: Input -> Int
part1 (Input rs ns) = length $ filter (inRangeTree $ toRangeTree rs) ns

data RangeTree = Leaf | Node Range RangeTree RangeTree
    deriving (Show, Eq)

toRangeTree :: [Range] -> RangeTree
toRangeTree = go . sort
  where
    go :: [Range] -> RangeTree
    go rs = case splitAt (length rs `div` 2) rs of
        (as, b : bs) -> Node b (go as) (go bs)
        _ -> Leaf

inRangeTree :: RangeTree -> Int -> Bool
inRangeTree Leaf _ = False
inRangeTree (Node (Range x y) l r) n
    | n < x = inRangeTree l n
    | n > y = inRangeTree r n
    | otherwise = True

part2 :: Input -> Int
part2 (Input rs _) = sum $ map (\(Range x y) -> y - x + 1) rs
