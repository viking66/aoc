{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day08Spec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import AOC.Solution (Solution (..))
import Y2025.Day08 (solutionTest)

shouldParse :: Solution a b c -> Text -> (a -> Expectation) -> Expectation
shouldParse sol input k =
    case sol.parse input of
        Left err ->
            expectationFailure $
                "Expected parse to succeed, but got Left: " <> T.unpack err
        Right a ->
            k a

spec :: Spec
spec = do
    describe "Y2025.Day08" $ do
        it "echoes the input for both parts" $
            shouldParse solutionTest exampleInput $ \parsed -> do
                solutionTest.part1 parsed `shouldBe` 40
                solutionTest.part2 parsed `shouldBe` 0 -- 25272

exampleInput :: Text
exampleInput =
    T.unlines
        [ "162,817,812"
        , "57,618,57"
        , "906,360,560"
        , "592,479,940"
        , "352,342,300"
        , "466,668,158"
        , "542,29,236"
        , "431,825,988"
        , "739,650,466"
        , "52,470,668"
        , "216,146,977"
        , "819,987,18"
        , "117,168,530"
        , "805,96,715"
        , "346,949,466"
        , "970,615,88"
        , "941,993,340"
        , "862,61,35"
        , "984,92,344"
        , "425,690,689"
        ]
