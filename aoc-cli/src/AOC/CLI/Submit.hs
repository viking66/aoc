{-# LANGUAGE OverloadedStrings #-}

module AOC.CLI.Submit (
    Part (..),
    submitAnswer,
) where

import AOC.CLI.Input (Day, Year, readSessionToken)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Network.HTTP.Req

data Part = Part1 | Part2
    deriving (Eq, Show)

-- | Submit an answer to Advent of Code.
--   Returns the raw HTML response body as Text so the caller can print/log it.
submitAnswer :: Year -> Day -> Part -> Text -> IO Text
submitAnswer year day which answer = do
    session <- readSessionToken
    runReq defaultHttpConfig $ do
        let url =
                https "adventofcode.com"
                    /~ year
                    /: "day"
                    /~ day
                    /: "answer"
            cookie = "session=" <> encodeUtf8 session
            ua =
                "aoc-cli (github.com/jason/aoc; contact: "
                    <> "jad658@gmail.com"
                    <> ")"
            levelText :: Text
            levelText =
                case which of
                    Part1 -> "1"
                    Part2 -> "2"

        r <-
            req
                POST
                url
                ( ReqBodyUrlEnc
                    ( "level" =: levelText
                        <> "answer" =: answer
                    )
                )
                bsResponse
                ( header "Cookie" cookie
                    <> header "User-Agent" ua
                )

        pure (decodeUtf8 (responseBody r))
