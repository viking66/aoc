{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day09Spec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import AOC.Solution (Solution (..))
import Y2025.Day09 (solution)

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
    describe "Y2025.Day09" $ do
        it "echoes the input for both parts" $
            shouldParse solution exampleInput $ \parsed -> do
                solution.part1 parsed `shouldBe` 50
                solution.part2 parsed `shouldBe` 0

exampleInput :: Text
exampleInput =
    T.unlines
        [ "7,1"
        , "11,1"
        , "11,7"
        , "9,7"
        , "9,5"
        , "2,5"
        , "2,3"
        , "7,3"
        ]
