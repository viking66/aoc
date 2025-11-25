{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}

module AOC.Solution
  ( Solution(..)
  , runSolution
  ) where

import           Data.Text     (Text)
import qualified Data.Text     as T
import qualified Data.Text.IO  as T

-- | A pure description of a day's solution.
--
--   'a'  - parsed representation of the input.
--   'b'  - answer for part 1.
--   'c'  - answer for part 2.
data Solution a b c = Solution
  { parse :: Text -> Either Text a
  , part1 :: a -> b
  , part2 :: a -> c
  }

-- | Run a 'Solution' given raw input.
--   Used by the CLI; your day modules stay pure.
runSolution :: (Show b, Show c) => Solution a b c -> Text -> IO ()
runSolution Solution{..} input =
  case parse input of
    Left err -> T.putStrLn ("Parse error: " <> err)
    Right x  -> do
      print (part1 x)
      print (part2 x)
