module Solutions.Y2026.Day03 (solution1, solution2) where

-- https://adventofcode.com/2026/day/3

import Data.HashSet qualified as Set
import Text.Megaparsec (parse)
import Text.Megaparsec.Char (char)

import Advent (Parser, Solution, lexeme)

type Point = (Int, Int)

data CheckMode = Rotation | NoRotation

parser :: Parser [Point]
parser = concatMap catMaybes . zipWith (\y xs -> (,y) <<$>> xs) [0 ..] <$> some pLine
 where
  pChar = (Just <$ char '#') <|> (const Nothing <$ char '.')
  pLine = zipWith (flip ($)) [0 ..] <$> lexeme (some pChar)

square :: Point -> Point -> [Point]
square (x1, y1) (x2, y2) = [(x1 - b, y1 + a), (x2 - b, y2 + a)]
 where
  a = x2 - x1
  b = y2 - y1

checkSquare :: CheckMode -> HashSet Point -> Int -> Point -> Int
checkSquare mode ps n p@(x1, y1) =
  (+ n) . length . filter (all (`Set.member` ps) . square p) $
    [(x2, y2) | (x2, y2) <- toList ps, x2 > x1, yPred y2]
 where
  yPred = case mode of NoRotation -> (== y1); Rotation -> (>= y1)

solution1 :: Solution Int
solution1 input = parse parser "" input >>= \ps -> pure . foldl' (checkSquare NoRotation (fromList ps)) 0 $ ps

solution2 :: Solution Int
solution2 input = parse parser "" input >>= \ps -> pure . foldl' (checkSquare Rotation (fromList ps)) 0 $ ps
