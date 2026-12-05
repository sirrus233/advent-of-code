module Solutions.Y2026.Day05 (solution1, solution2) where

-- https://adventofcode.com/2026/day/5

import Data.Char (digitToInt, intToDigit)
import Data.HashSet qualified as Set
import Data.Text qualified as T
import Data.Tuple.Extra (both)
import Relude.Unsafe (read)
import Text.Megaparsec (parse, try)
import Text.Megaparsec.Char (char, digitChar, string)

import Advent (Parser, Solution, lexeme)

data Button = Con Int | Times Int | Div Int | Replace Int Int | Oct | Bksp

parser :: Parser [Button]
parser = some $ lexeme (char '[' *> pButton <* char ']')
 where
  pButton =
    try (uncurry Replace . both digitToInt <$> ((,) <$> (digitChar <* string "->") <*> digitChar))
      <|> try (Times . digitToInt <$> (char '*' *> digitChar))
      <|> try (Div . digitToInt <$> (char '/' *> digitChar))
      <|> try (Con . digitToInt <$> digitChar)
      <|> try (Oct <$ string "oct")
      <|> (Bksp <$ string "bksp")

base8 :: Int -> Int
base8 = read @Int . go ""
 where
  go xs n = case n `divMod` 8 of
    (d, r) | d == 0 -> intToDigit r : xs
    (d, r) -> go (intToDigit r : xs) d

pressButton :: Int -> Button -> Int
pressButton n =
  safety . \case
    Con a -> 10 * n + a
    Times a -> n * a
    Div a -> n `div` a
    Replace a b -> read @Int . toString $ T.replace (show a) (show b) (show n)
    Oct -> base8 n
    Bksp -> n `div` 10
 where
  safety x = if x < 10000 then x else n

pressManyButtons :: [Button] -> Int
pressManyButtons buttons = sum $ go Set.empty 0
 where
  go memo n | n `Set.member` memo = memo
  go memo n = foldl' (\m -> go m . pressButton n) (Set.insert n memo) buttons

solution1 :: Solution Int
solution1 input = sum . Set.fromList . map (foldl' pressButton 0) . combos <$> parse parser "" input
 where
  combos :: [Button] -> [[Button]]
  combos buttons = [[a, b, c] | a <- buttons, b <- buttons, c <- buttons]

solution2 :: Solution Int
solution2 input = pressManyButtons <$> parse parser "" input
