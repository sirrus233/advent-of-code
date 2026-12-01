module Solutions.Y2026.Day01 (solution1, solution2) where

-- https://adventofcode.com/2026/day/1

import Data.HashMap.Strict qualified as Map
import Data.List.NonEmpty qualified as NE
import Text.Megaparsec (parse)
import Text.Megaparsec.Char.Lexer (decimal)

import Advent (Parser, Solution, lexeme)

parser :: Parser (NonEmpty Int)
parser = NE.some1 $ lexeme decimal

incrCount :: HashMap Int Int -> Int -> HashMap Int Int
incrCount m k = Map.insert k (Map.lookupDefault 0 k m + 1) m

topN :: Int -> HashMap Int Int -> [Int]
topN n = take n . map fst . sortWith (Down . snd) . Map.toList

bottomN :: Int -> HashMap Int Int -> [Int]
bottomN n = take n . map fst . sortWith snd . Map.toList

solution1 :: Solution Int
solution1 input = product . topN 3 . foldl' incrCount Map.empty <$> parse parser "" input

solution2 :: Solution Int
solution2 input = product . bottomN 3 . foldl' incrCount Map.empty <$> parse parser "" input
