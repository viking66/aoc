{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day05Spec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import AOC.Solution (Solution (..))
import Y2025.Day05 (solution)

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
    describe "Y2025.Day05" $ do
        it "echoes the input for both parts" $
            shouldParse solution exampleInput $ \parsed -> do
                solution.part1 parsed `shouldBe` 3
                solution.part2 parsed `shouldBe` 14

exampleInput :: Text
exampleInput =
    T.unlines
        [ "3-5"
        , "10-14"
        , "16-20"
        , "12-18"
        , ""
        , "1"
        , "5"
        , "8"
        , "11"
        , "17"
        , "32"
        ]
