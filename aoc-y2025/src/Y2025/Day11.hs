{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day11 (
    solution,
) where

import AOC.Solution
import Control.Monad (void)
import Data.Char (isAsciiLower)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Text.Megaparsec (
    Parsec,
    eof,
    errorBundlePretty,
    many,
    parse,
    satisfy,
    sepEndBy1,
    some,
    (<|>),
 )
import Text.Megaparsec.Char (char, eol, hspace1)

solution :: Solution (Map Text [Text]) Int Int
solution =
    Solution
        { parse = parse'
        , part1 = part1
        , part2 = part2
        }

type Parser = Parsec Void Text

parse' :: Text -> Either Text (Map Text [Text])
parse' t =
    case parse linesP "<input>" t of
        Left err -> Left (T.pack (errorBundlePretty err))
        Right m -> Right m
  where
    linesP :: Parser (Map Text [Text])
    linesP = M.fromList <$> many lineP <* eof

    lineP :: Parser (Text, [Text])
    lineP = do
        k <- ident
        void (char ':' >> hspace1)
        vs <- ident `sepEndBy1` hspace1
        void eol <|> eof
        pure (k, vs)

    ident = T.pack <$> some (satisfy isAsciiLower)

part1 :: Map Text [Text] -> Int
part1 m = go "you"
  where
    go t = case M.lookup t m of
        Nothing -> 0
        Just ts -> sum $ map go' ts
    go' "out" = 1
    go' t = go t

part2 :: Map Text [Text] -> Int
part2 = const 0
