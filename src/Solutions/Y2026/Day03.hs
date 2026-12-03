module Solutions.Y2026.Day03 (solution1, solution2) where

-- https://adventofcode.com/2026/day/3

import Data.Foldable (maximum)
import Data.HashSet qualified as Set
import Text.Megaparsec (parse)
import Text.Megaparsec.Char (char)

import Advent (Parser, Solution, lexeme)

type Point = (Int, Int)

parser :: Parser [Point]
parser = concatMap catMaybes . zipWith (\y xs -> (,y) <<$>> xs) [0 ..] <$> some pLine
 where
  pChar = (Just <$ char '#') <|> (const Nothing <$ char '.')
  pLine = zipWith (flip ($)) [0 ..] <$> lexeme (some pChar)

maxWidth :: [Point] -> Int
maxWidth = fst . maximum

maxHeight :: [Point] -> Int
maxHeight = maxWidth . map swap

square :: Point -> Point -> [Point]
square (x1, y1) (x2, y2) = [(x1, y1), (x1 + a, y1 + b), (x1 - b, y1 + a), (x2 - b, y2 + a)]
 where
  a = x2 - x1
  b = y2 - y1

checkSquare :: Int -> HashSet Point -> Int -> Point -> Int
checkSquare w ps n p@(_, y1) = checkSquare' w y1 ps n p

checkSquare' :: Int -> Int -> HashSet Point -> Int -> Point -> Int
checkSquare' w h ps n p@(x1, y1) =
  (+ n) . length . filter (all (`Set.member` ps) . square p) $ [(x, y) | x <- [x1 + 1 .. w], y <- [y1 .. h]]

solution1 :: Solution Int
solution1 input = parse parser "" input >>= \ps -> pure . foldl' (checkSquare (maxWidth ps) (fromList ps)) 0 $ ps

solution2 :: Solution Int
solution2 input = parse parser "" input >>= \ps -> pure . foldl' (checkSquare' (maxWidth ps) (maxHeight ps) (fromList ps)) 0 $ ps
