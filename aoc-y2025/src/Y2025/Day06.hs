{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day06 (
    solution,
) where

import AOC.Solution
import Data.List (transpose, unsnoc)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

data Expression = Add [Int] | Mult [Int]

solution :: Solution Text Int Int
solution =
    Solution
        { parse = Right
        , part1 = either (const 0) (sum . map apply) . parse1
        , part2 = either (const 0) (sum . map apply) . parse2
        }

parse1 :: Text -> Either Text [Expression]
parse1 = traverse toExpr . transpose . map T.words . T.lines
  where
    toExpr :: [Text] -> Either Text Expression
    toExpr ts = case unsnoc ts of
        Nothing -> Left "unsnoc failed"
        Just (xs, x) -> toOp x <*> traverse toInt xs
    toOp = \case
        "+" -> Right Add
        "*" -> Right Mult
        x -> Left $ "unknown op: " <> x
    toInt x = maybe (Left $ "not an int: " <> x) Right $ readMaybe (T.unpack x)

parse2 :: Text -> Either Text [Expression]
parse2 = traverse toExpr . splitWith ((== "") . T.strip) . T.transpose . T.lines
  where
    toExpr :: [Text] -> Either Text Expression
    toExpr = \case
        [] -> Left "empty expression"
        (x : xs) -> case T.unsnoc x of
            Nothing -> Left "empty text"
            Just (t, c) -> toOp c <*> traverse toInt (t : xs)
    toOp = \case
        '+' -> Right Add
        '*' -> Right Mult
        _ -> Left "unknown op: "
    toInt x = maybe (Left $ "not an int: " <> x) Right . readMaybe . T.unpack $ T.strip x

apply :: Expression -> Int
apply = \case
    Add ns -> sum ns
    Mult ns -> product ns

splitWith :: (a -> Bool) -> [a] -> [[a]]
splitWith _ [] = []
splitWith p xs =
    let (chunk, rest) = break p xs
     in case rest of
            [] -> [chunk]
            (_ : xs') -> chunk : splitWith p xs'
