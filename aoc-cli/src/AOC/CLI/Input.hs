{-# LANGUAGE OverloadedStrings #-}

module AOC.CLI.Input (
    Year,
    Day,
    loadInput,
    readSessionToken,
) where

import Control.Monad (unless)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Text.IO qualified as T
import Network.HTTP.Req
import System.Directory (
    createDirectoryIfMissing,
    doesFileExist,
 )
import System.Environment (lookupEnv)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))

type Year = Int
type Day = Int

-- Public API ---------------------------------------------------------------

loadInput :: Year -> Day -> IO Text
loadInput year day = do
    let path = inputPath year day
    cached <- doesFileExist path
    if cached
        then T.readFile path
        else do
            putStrLn $
                "No cached input for "
                    <> show year
                    <> " day "
                    <> show day
                    <> ", downloading..."
            input <- downloadInput year day
            createDirectoryIfMissing True (takeDirectory path)
            T.writeFile path input
            pure input

-- Internal helpers ---------------------------------------------------------

inputPath :: Year -> Day -> FilePath
inputPath year day =
    "inputs" </> show year </> ("day" <> pad2 day <> ".txt")

pad2 :: Int -> String
pad2 n
    | n < 0 = error "negative day"
    | n < 10 = '0' : show n
    | otherwise = show n

downloadInput :: Year -> Day -> IO Text
downloadInput year day = do
    session <- readSessionToken
    runReq defaultHttpConfig $ do
        let url =
                https "adventofcode.com"
                    /~ year
                    /: "day"
                    /~ day
                    /: "input"
            cookie = "session=" <> encodeUtf8 session
            ua =
                "aoc-cli (github.com/jason/aoc; contact: "
                    <> "jad658@gmail.com"
                    <> ")" -- tweak as you like
        r <-
            req
                GET
                url
                NoReqBody
                bsResponse
                ( header "Cookie" cookie
                    <> header "User-Agent" ua
                )
        pure (decodeUtf8 (responseBody r))

readSessionToken :: IO Text
readSessionToken = do
    env <- lookupEnv "AOC_SESSION"
    case env of
        Just t
            | not (null t) ->
                pure (T.strip (T.pack t))
        _ -> do
            let path = ".aoc-session"
            exists <- doesFileExist path
            unless exists $
                die $
                    unlines
                        [ "AoC session token not found."
                        , "Either set the AOC_SESSION environment variable,"
                        , "or create a file called .aoc-session in the project"
                        , "containing your Advent of Code session token."
                        ]
            T.strip <$> T.readFile path
