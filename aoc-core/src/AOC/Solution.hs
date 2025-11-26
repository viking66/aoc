{-# LANGUAGE OverloadedStrings #-}

module AOC.Solution (
    Solution (..),
    runSolution,
) where

import Data.Text (Text)
import Data.Text.IO qualified as T

data Solution a b c = Solution
    { parse :: Text -> Either Text a
    , part1 :: a -> b
    , part2 :: a -> c
    }

runSolution :: (Show b, Show c) => Solution a b c -> Text -> IO ()
runSolution solution input =
    case solution.parse input of
        Left err -> T.putStrLn ("Parse error: " <> err)
        Right x -> do
            print (solution.part1 x)
            print (solution.part2 x)
