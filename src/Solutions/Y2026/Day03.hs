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

square :: Point -> Int -> [Point]
square (x1, y1) x2 = [(x1, y1), (x2, y1), (x1, y1 + sideLen), (x2, y1 + sideLen)]
 where
  sideLen = x2 - x1

rotSquare :: Point -> Point -> [Point]
rotSquare (x1, y1) (x2, y2) = [(x1, y1), (x1 + h, y1 + v), (x1 - v, y1 + h), (x2 - v, y2 + h)]
 where
  h = x2 - x1
  v = y2 - y1

checkSquare :: Int -> HashSet Point -> Int -> Point -> Int
checkSquare w ps n p@(x1, _) = (+ n) . length . filter (all (`Set.member` ps) . square p) $ [x1 + 1 .. w]

checkSquare' :: Int -> Int -> HashSet Point -> Int -> Point -> Int
checkSquare' w h ps n p@(x1, y1) =
  (+ n) . length . filter (all (`Set.member` ps) . rotSquare p) $ [(x, y) | x <- [x1 + 1 .. w], y <- [y1 .. h]]

solution1 :: Solution Int
solution1 input = parse parser "" input >>= \ps -> pure . foldl' (checkSquare (maxWidth ps) (fromList ps)) 0 $ ps

solution2 :: Solution Int
solution2 input = parse parser "" input >>= \ps -> pure . foldl' (checkSquare' (maxWidth ps) (maxHeight ps) (fromList ps)) 0 $ ps
