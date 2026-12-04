module Solutions.Y2026.Day04 (solution1, solution2) where

-- https://adventofcode.com/2026/day/4

import Data.List.Extra (chunksOf)
import Data.List.NonEmpty qualified as NE
import Text.Megaparsec (parse)
import Text.Megaparsec.Char (char, letterChar)

import Advent (Parser, Solution, lexeme)

data Color = Red | Orange | Yellow | Green | Blue | Violet | Wild deriving (Eq, Show)

type BarCode = NonEmpty Color

parser :: Parser (NonEmpty BarCode)
parser = NE.some1 . lexeme . NE.some1 $ letterChar <|> char '?' >>= color
 where
  color = \case
    'r' -> pure Red
    'o' -> pure Orange
    'y' -> pure Yellow
    'g' -> pure Green
    'b' -> pure Blue
    'v' -> pure Violet
    '?' -> pure Wild
    _ -> fail "Unknown color."

colorEq :: Color -> Color -> Bool
colorEq a b
  | a == Wild || b == Wild = True
  | otherwise = a == b

normalize :: [Color] -> [Color] -> [Color]
normalize as bs = zipWith (\a b -> if a == Wild then b else a) as (pad bs as)
 where
  pad xs ys = if length xs < length ys then xs <> replicate (length ys - length xs) Wild else xs

bestCost :: BarCode -> Int
bestCost bar = go [head bar] (chunksOf 1 bar')
 where
  bar' = toList bar

  go window [] = length window
  go window (chunk : chunks) =
    if and $ zipWith colorEq window chunk
      then go (normalize window chunk) chunks
      else go (take w bar') (chunksOf w bar')
   where
    w = length window + 1

solution1 :: Solution Int
solution1 input = sum . fmap bestCost <$> parse parser "" input

solution2 :: Solution Int
solution2 input = bestCost . join <$> parse parser "" input
