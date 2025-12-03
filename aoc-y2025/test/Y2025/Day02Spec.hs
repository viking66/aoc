{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day02Spec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import AOC.Solution (Solution (..))
import Y2025.Day02 (solution)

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
    describe "Y2025.Day02" $ do
        it "echoes the input for both parts" $
            shouldParse solution exampleInput $ \parsed -> do
                solution.part1 parsed `shouldBe` 1227775554
                solution.part2 parsed `shouldBe` 4174379265

exampleInput :: Text
exampleInput =
    "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,1698522-1698528,446443-446449,38593856-38593862,565653-565659,824824821-824824827,2121212118-2121212124"
