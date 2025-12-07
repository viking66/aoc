{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day07 (
    solution,
) where

import AOC.Solution
import Control.Monad.State.Strict (MonadState (get), State, evalState, modify')
import Data.Bool (bool)
import Data.List (find, nub, partition)
import Data.Map.Strict qualified as M
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

data Diagram = Diagram Int [[Int]]

solution :: Solution Diagram Int Int
solution =
    Solution
        { parse = parse
        , part1 = part1
        , part2 = part2
        }

parse :: Text -> Either Text Diagram
parse = toDiagram . splitAt 1 . T.lines
  where
    toDiagram ([x], xs) = Diagram <$> findStart x <*> findSplitters xs
    toDiagram _ = Left "failed to parse diagram"

    findStart =
        maybe (Left "no start") (Right . fst)
            . find ((== 'S') . snd)
            . zip [0 ..]
            . T.unpack

    findSplitters = Right . map findSplitter

    findSplitter =
        mapMaybe (\(n, c) -> bool Nothing (Just n) $ c == '^')
            . zip [0 ..]
            . T.unpack

part1 :: Diagram -> Int
part1 (Diagram start splitters) = fst $ foldl' applySplits (0, [start]) splitters
  where
    applySplits (n, beams) ss =
        let (hits, misses) = partition (`elem` ss) beams
         in (n + length hits, nub (split hits ++ misses))
    split = foldl' (\xs x -> (x - 1) : (x + 1) : xs) []

part2 :: Diagram -> Int
part2 (Diagram start splitters) = evalState (go start 0) M.empty
  where
    len = length splitters

    go :: Int -> Int -> State (M.Map (Int, Int) Int) Int
    go beam i
        | i == len = pure 1
        | otherwise = memo (beam, i) $ do
            if beam `elem` splitters !! i
                then (+) <$> go (beam - 1) (i + 1) <*> go (beam + 1) (i + 1)
                else go beam (i + 1)

memo :: (Ord k) => k -> State (M.Map k v) v -> State (M.Map k v) v
memo key compute = do
    cache <- get
    case M.lookup key cache of
        Just v -> pure v
        Nothing -> do
            v <- compute
            modify' (M.insert key v)
            pure v
