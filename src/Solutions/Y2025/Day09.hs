module Solutions.Y2025.Day09 (solution1, solution2) where

-- https://adventofcode.com/2025/day/9

import Advent (Parser, Solution, lexeme)
import Data.Foldable (maximum)
import Data.List.NonEmpty (some1)
import Text.Megaparsec (parse)
import Text.Megaparsec.Char (char)
import Text.Megaparsec.Char.Lexer (decimal)

type Point = (Integer, Integer)
data Orientation = Horizontal | Vertical
data Segment = Segment (Point, Point) Orientation
data SegmentWindow = SegmentWindow Segment Segment Segment

mkSegment :: Point -> Point -> Maybe Segment
mkSegment p1@(x1, y1) p2@(x2, y2) = Segment (p1, p2) <$> orientation
  where
    orientation
        | x1 == x2 = Just Vertical
        | y1 == y2 = Just Horizontal
        | otherwise = Nothing

pointParser :: Parser (NonEmpty Point)
pointParser = some1 $ lexeme ((,) <$> decimal <* char ',' <*> decimal)

segmentParser :: Parser [Segment]
segmentParser = pointParser >>= \(p :| ps) -> traverse (check . uncurry mkSegment) $ zip (p : ps) (ps <> [p])
  where
    check = maybe (fail "Invalid segment.") pure

pairs :: [Point] -> [(Point, Point)]
pairs ps = [(p1, p2) | p1 <- ps, p2 <- ps, p1 /= p2]

rectArea :: Point -> Point -> Integer
rectArea (a1, b1) (a2, b2) = (abs (a1 - a2) + 1) * (abs (b1 - b2) + 1)

segLength :: Segment -> Integer
segLength (Segment (p1, p2) Horizontal) = abs $ fst p1 - fst p2
segLength (Segment (p1, p2) Vertical) = abs $ snd p1 - snd p2

blackTiles :: [Segment] -> [Segment]
blackTiles [] = []
blackTiles [_] = []
blackTiles (s1 : s2 : segs) = longest . foldl' blacks ([], [], SegmentWindow s1 s2) $ drop 2 segs <> [s1, s2]
  where
    longest (bs1, bs2, _)
        | sum (map segLength bs1) > sum (map segLength bs2) = bs1
        | otherwise = bs2

    blacks :: ([Segment], [Segment], Segment -> SegmentWindow) -> Segment -> ([Segment], [Segment], Segment -> SegmentWindow)
    blacks (bs1, bs2, mkWindow) = undefined

solution1 :: Solution Integer
solution1 input = maximum . fmap (uncurry rectArea) . pairs . toList <$> parse pointParser "" input

solution2 :: Solution Integer
solution2 input = 0 <$ parse segmentParser "" input
