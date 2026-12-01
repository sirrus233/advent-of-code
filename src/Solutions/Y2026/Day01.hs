module Solutions.Y2026.Day01 (solution1, solution2) where

-- https://adventofcode.com/2026/day/1

import Control.Applicative.Combinators.NonEmpty qualified as NE
import Data.List.NonEmpty qualified as NE
import Text.Megaparsec (parse)

import Advent (Parser, Solution)

parser :: Parser Int
parser = pure 0

solution1 :: Solution Int
solution1 input = 0 <$ parse parser "" input

solution2 :: Solution Int
solution2 input = 0 <$ parse parser "" input
