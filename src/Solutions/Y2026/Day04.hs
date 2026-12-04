module Solutions.Y2026.Day04 (solution1, solution2) where

-- https://adventofcode.com/2026/day/4

import Data.Foldable (minimum)
import Data.List.NonEmpty qualified as NE
import Text.Megaparsec (parse)
import Text.Megaparsec.Char (char, letterChar)

import Advent (Parser, Solution, lexeme)

data Color = Red | Orange | Yellow | Green | Blue | Violet | Wild deriving (Eq)

colorEq :: Color -> Color -> Bool
colorEq Wild _ = True
colorEq _ Wild = True
colorEq a b = a == b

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

allColors :: (Color -> a) -> [a]
allColors f = [f Red, f Orange, f Yellow, f Green, f Blue, f Violet]

bestCost :: BarCode -> Int
bestCost bar = go [] (toList bar)
 where
  go [] (_ : cs) = minimum . allColors $ \k -> go [k] cs
  go is [] = length is
  go is (c : cs) =
    if all (uncurry colorEq) $ zip (cycle is) (toList bar)
      then length is
      else case c of
        Wild -> minimum . allColors $ \k -> go (is <> [k]) cs
        _ -> go (is <> [c]) cs

solution1 :: Solution Int
solution1 input = sum . fmap bestCost <$> parse parser "" input

solution2 :: Solution Int
solution2 input = 0 <$ parse parser "" input
