{-# LANGUAGE OverloadedStrings #-}

module Y2025.Day10 (
    solution,
) where

import AOC.Solution
import Control.Applicative (Alternative ((<|>)), some)
import Data.List (find, (!?))
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Debug.Trace (trace)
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

data Machine = Machine [ButtonState] Buttons Joltage
    deriving (Show, Eq)

data ButtonState = Off | On
    deriving (Show, Eq)

type Buttons = [[Int]]
type Joltage = [Int]

solution :: Solution [Machine] Int Int
solution =
    Solution
        { parse = parseMachine
        , part1 = part1
        , part2 = part2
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
part1 =
    sum . map (\(Machine target buttons _) -> countPresses target (allSeqs buttons))
  where
    allSeqs as = [] : concatMap (\bs -> map (: bs) as) (allSeqs as)
    countPresses target =
        maybe 0 fst
            . find ((== target) . snd)
            . (\ss -> zip (map length ss) (map (foldl' update initialState) ss))
      where
        update bs ns = zipWith (\i b -> (if i `elem` ns then toggle b else b)) [0 ..] bs
        initialState = replicate (length target) Off
        toggle x = if x == On then Off else On

part2 :: [Machine] -> Int
part2 =
    sum . map solveMachine
  where
    solveMachine :: Machine -> Int
    solveMachine (Machine _ buttons target) = fromMaybe 0 (fst (go M.empty 0 target))
      where
        pressPool = concatMap (maxCopies target) buttons

        go
            :: M.Map (Int, [Int]) (Maybe Int)
            -> Int
            -> [Int]
            -> (Maybe Int, M.Map (Int, [Int]) (Maybe Int))
        go memo i t'
            | all (== 0) t' = (Just 0, memo)
            | any (< 0) t' = (Nothing, memo)
            | i >= length pressPool = (Nothing, memo)
            | otherwise = trace (show i <> "--" <> show t') $
                case M.lookup (i, t') memo of
                    Just cached -> (cached, memo)
                    Nothing ->
                        let x = pressPool !! i

                            (takeRes, memo1) = go memo (i + 1) (mashButtons t' x)
                            takeRes' = (1 +) <$> takeRes

                            (skipRes, memo2) = go memo1 (i + 1) t'

                            res = minMaybe takeRes' skipRes
                            memo3 = M.insert (i, t') res memo2
                         in (res, memo3)

    minMaybe (Just a) (Just b) = Just (min a b)
    minMaybe (Just a) Nothing = Just a
    minMaybe Nothing (Just b) = Just b
    minMaybe Nothing Nothing = Nothing

    mashButtons t' bs = zipWith (\i x -> if i `elem` bs then x - 1 else x) [0 ..] t'

    maxCopies t bs = replicate k bs
      where
        k = minimum' (mapMaybe (t !?) bs)
        minimum' [] = 0
        minimum' xs = minimum xs
