module Solutions.Y2026.Day02 (solution1, solution2) where

-- https://adventofcode.com/2026/day/2

import Data.List.NonEmpty qualified as NE
import Text.Megaparsec (parse)
import Text.Megaparsec.Char (letterChar)

import Advent (Parser, Solution)

data Color = Red | Orange | Yellow | Green | Blue | Violet deriving (Eq, Enum)

parser :: Parser (NonEmpty Color)
parser = NE.some1 (letterChar >>= color)
 where
  color = \case
    'r' -> pure Red
    'o' -> pure Orange
    'y' -> pure Yellow
    'g' -> pure Green
    'b' -> pure Blue
    'v' -> pure Violet
    _ -> fail "Unknown color."

distance :: Color -> Color -> Int
distance c1 c2
  | c1 == c2 = 6
  | otherwise = (fromEnum c2 - fromEnum c1) `mod` 6

runRobot :: NonEmpty Color -> Int
runRobot = fst . foldl' (\(d, c0) c1 -> (d + distance c0 c1, c1)) (0, Red)

optimizeRobot :: NonEmpty Color -> NonEmpty Color
optimizeRobot = NE.sortWith (Down . fromEnum')
 where
  fromEnum' Red = 6
  fromEnum' c = fromEnum c

solution1 :: Solution Int
solution1 input = runRobot <$> parse parser "" input

solution2 :: Solution Int
solution2 input = runRobot . optimizeRobot <$> parse parser "" input
