{-# LANGUAGE OverloadedStrings #-}

module AOC.CLI (
    run,
    registry,
) where

import AOC.CLI.Input (Day, Year, loadInput)
import AOC.CLI.Submit (Part (..), submitAnswer)
import AOC.Solution
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.IO qualified as T
import System.Environment (getArgs)
import Y2025.Day01 qualified as D01
import Y2025.Day02 qualified as D02
import Y2025.Day03 qualified as D03
import Y2025.Day04 qualified as D04
import Y2025.Day05 qualified as D05
import Y2025.Day06 qualified as D06
import Y2025.Day07 qualified as D07
import Y2025.Day08 qualified as D08
import Y2025.Day09 qualified as D09
import Y2025.Day10 qualified as D10
import Y2025.Day11 qualified as D11

-- Existential wrapper so we can store heterogeneous solutions in the registry.
data SomeSolution
    = forall a b c. (Show b, Show c) => SomeSolution (Solution a b c)

registry :: Map.Map (Year, Day) SomeSolution
registry =
    Map.fromList
        [ ((2025, 1), SomeSolution D01.solution)
        , ((2025, 2), SomeSolution D02.solution)
        , ((2025, 3), SomeSolution D03.solution)
        , ((2025, 4), SomeSolution D04.solution)
        , ((2025, 5), SomeSolution D05.solution)
        , ((2025, 6), SomeSolution D06.solution)
        , ((2025, 7), SomeSolution D07.solution)
        , ((2025, 8), SomeSolution D08.solution)
        , ((2025, 9), SomeSolution D09.solution)
        , ((2025, 10), SomeSolution D10.solution)
        , ((2025, 11), SomeSolution D11.solution)
        ]

-- Submission mode for the CLI.
data SubmitMode
    = RunOnly
    | SubmitOne Part
    | SubmitBoth
    deriving (Eq, Show)

run :: IO ()
run = do
    args <- getArgs
    case args of
        [yearStr, dayStr] ->
            case (reads yearStr, reads dayStr) of
                ([(year, "")], [(day, "")]) ->
                    runDayCLI RunOnly year day
                _ -> putStrLn usage
        [yearStr, dayStr, flag] ->
            case (reads yearStr, reads dayStr, parseFlag flag) of
                ([(year, "")], [(day, "")], Just mode) ->
                    runDayCLI mode year day
                _ ->
                    putStrLn usage
        _ -> putStrLn usage
  where
    usage =
        unlines
            [ "Usage:"
            , "  aoc YEAR DAY"
            , "  aoc YEAR DAY [--submit1 | --submit2 | --submit-both]"
            , ""
            , "Examples:"
            , "  aoc 2025 1"
            , "  aoc 2025 1 --submit1"
            , "  aoc 2025 1 --submit-both"
            ]

    parseFlag :: String -> Maybe SubmitMode
    parseFlag "--submit1" = Just (SubmitOne Part1)
    parseFlag "--submit2" = Just (SubmitOne Part2)
    parseFlag "--submit-both" = Just SubmitBoth
    parseFlag _ = Nothing

runDayCLI :: SubmitMode -> Year -> Day -> IO ()
runDayCLI mode year day =
    case Map.lookup (year, day) registry of
        Nothing ->
            putStrLn $
                "No solution registered for "
                    <> show year
                    <> " day "
                    <> show day
        Just (SomeSolution solution) -> do
            input <- loadInput year day
            case solution.parse input of
                Left err ->
                    putStrLn ("Parse error: " <> T.unpack err)
                Right x -> do
                    let ans1 = solution.part1 x
                        ans2 = solution.part2 x
                        ans1Txt = T.pack (show ans1)
                        ans2Txt = T.pack (show ans2)

                    -- Always print results locally.
                    print ans1
                    print ans2

                    -- Optionally submit to AoC.
                    case mode of
                        RunOnly ->
                            pure ()
                        SubmitOne which ->
                            submitOne which ans1Txt ans2Txt
                        SubmitBoth -> do
                            _ <- submitAndReport Part1 ans1Txt
                            _ <- submitAndReport Part2 ans2Txt
                            pure ()
          where
            submitOne which a1 a2 =
                case which of
                    Part1 -> do
                        _ <- submitAndReport Part1 a1
                        pure ()
                    Part2 -> do
                        _ <- submitAndReport Part2 a2
                        pure ()

            submitAndReport which answer = do
                putStrLn $
                    "Submitting part "
                        <> case which of
                            Part1 -> "1"
                            Part2 -> "2"
                        <> " answer to Advent of Code..."
                resp <- submitAnswer year day which answer
                T.putStrLn resp
