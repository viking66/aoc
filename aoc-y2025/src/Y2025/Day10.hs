{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day10 (
    solution,
) where

import AOC.Solution
import Control.Applicative (Alternative ((<|>)), some)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Text.Megaparsec (
    MonadParsec (eof),
    Parsec,
    errorBundlePretty,
    parse,
    sepBy,
    sepBy1,
    sepEndBy1,
 )
import Text.Megaparsec.Char (char, eol, space1)
import Text.Megaparsec.Char.Lexer qualified as L

data Machine = Machine
    { diagram :: [ButtonState]
    , buttons :: [[Int]]
    , joltage :: [Int]
    }
    deriving (Show, Eq)

data ButtonState = Off | On
    deriving (Show, Eq)

flip' :: ButtonState -> ButtonState
flip' = \case
    Off -> On
    On -> Off

solution :: Solution [Machine] Int Int
solution =
    Solution
        { parse = parseMachine
        , part1 = part1
        , part2 = const 0
        }

type Parser = Parsec Void String

parseMachine :: Text -> Either Text [Machine]
parseMachine input =
    case parse (machinesP <* eof) "<input>" (T.unpack input) of
        Left err -> Left (T.pack (errorBundlePretty err))
        Right ms -> Right ms

machinesP :: Parser [Machine]
machinesP = sepEndBy1 machineP eol

machineP :: Parser Machine
machineP = do
    d <- diagramP
    space1
    bs <- some (buttonsP <* space1)
    Machine d bs <$> joltageP

diagramP :: Parser [ButtonState]
diagramP = do
    _ <- char '['
    ds <- some buttonStateP
    _ <- char ']'
    pure ds

buttonStateP :: Parser ButtonState
buttonStateP = (Off <$ char '.') <|> (On <$ char '#')

buttonsP :: Parser [Int]
buttonsP = do
    _ <- char '('
    xs <- L.decimal `sepBy1` char ','
    _ <- char ')'
    pure xs

joltageP :: Parser [Int]
joltageP = do
    _ <- char '{'
    xs <- L.decimal `sepBy` char ','
    _ <- char '}'
    pure xs

part1 :: [Machine] -> Int
part1 = sum . map countPresses
  where
    countPresses m =
        maybe 0 fst
            . find ((== m.diagram) . snd)
            . (\ss -> zip (map length ss) (map (toggle (replicate (length m.diagram) Off)) ss))
            $ allSeqs m.buttons
    allSeqs as = [] : concatMap (\bs -> map (: bs) as) (allSeqs as)
    toggle = foldl' toggle1
    toggle1 bs ns = zipWith (\i b -> (if i `elem` ns then flip' b else b)) [0 ..] bs
