{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day11Spec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import AOC.Solution (Solution (..))
import Y2025.Day11 (solution)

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
    describe "Y2025.Day11" $ do
        it "echoes the input for both parts" $
            shouldParse solution exampleInput $ \parsed -> do
                solution.part1 parsed `shouldBe` 5
                solution.part2 parsed `shouldBe` 0

exampleInput :: Text
exampleInput =
    T.unlines
        [ "aaa: you hhh"
        , "you: bbb ccc"
        , "bbb: ddd eee"
        , "ccc: ddd eee fff"
        , "ddd: ggg"
        , "eee: out"
        , "fff: out"
        , "ggg: out"
        , "hhh: ccc fff iii"
        , "iii: out"
        ]
