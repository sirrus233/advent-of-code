module Solutions.Y2026.Day08 (solution1, solution2) where

-- https://adventofcode.com/2026/day/8

import Data.Tuple.Extra (uncurry3)
import Text.Megaparsec (parse)
import Text.Megaparsec.Char (letterChar, string)
import Text.Megaparsec.Char.Lexer (decimal)

import Advent (Parser, Solution, lexeme)

parser :: Parser (String, Int, Int)
parser = (,,) <$> pSeed <*> pStart <*> pLength
 where
  pSeed = lexeme (string "Seed:") *> lexeme (some letterChar)
  pStart = lexeme (string "Password start:") *> lexeme decimal
  pLength = lexeme (string "Password length:") *> lexeme decimal

password :: String -> Int -> Int -> String
password seed start len = go 1 seed
 where
  go n p
    | length p > start + len = take len . drop (start - 1) $ p
    | otherwise = go (n + 1) $ p <> (reverse . take n . drop (n - 1) $ p)

solution1 :: Solution String
solution1 input = uncurry3 password <$> parse parser "" input

solution2 :: Solution String
solution2 input = "" <$ parse parser "" input
