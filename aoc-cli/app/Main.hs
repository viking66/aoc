{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE OverloadedStrings         #-}

module Main where

import           AOC.Solution
import qualified Data.Map.Strict      as Map
import           Data.Maybe           (fromMaybe)
import           Data.Text            (Text)
import qualified Data.Text.IO         as T
import           System.Environment   (getArgs)
import           System.FilePath      ((</>))
import           Y2025.Day01          (solution)

-- Simple types for now
type Year = Int
type Day  = Int

-- Existential wrapper around any (Solution a b c) with Showable answers
data SomeSolution =
  forall a b c. (Show b, Show c) => SomeSolution (Solution a b c)

solutions :: Map.Map (Year, Day) SomeSolution
solutions = Map.fromList
  [ ((2025, 1), SomeSolution solution)
  -- Add more days as you go:
  -- , ((2025, 2), SomeSolution Y2025.Day02.solution)
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [yearStr, dayStr] ->
      case (reads yearStr, reads dayStr) of
        ([(year, "")], [(day, "")]) -> runDayCLI year day
        _ -> putStrLn usage
    _ -> putStrLn usage
  where
    usage =
      "Usage: aoc YEAR DAY\n\n\
      \Example: aoc 2025 1"

runDayCLI :: Year -> Day -> IO ()
runDayCLI year day =
  case Map.lookup (year, day) solutions of
    Nothing ->
      putStrLn $ "No solution registered for " <> show year <> " day " <> show day
    Just (SomeSolution sol) -> do
      input <- loadInput year day
      runSolution sol input

-- For now: local file only.
-- Later we'll add download + caching here.
loadInput :: Year -> Day -> IO Text
loadInput year day = do
  let path = "inputs" </> show year </> ("day" <> pad2 day <> ".txt")
  T.readFile path

pad2 :: Int -> String
pad2 n
  | n < 0     = error "negative day"
  | n < 10    = '0' : show n
  | otherwise = show n
