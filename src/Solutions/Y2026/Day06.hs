module Solutions.Y2026.Day06 (solution1, solution2) where

-- https://adventofcode.com/2026/day/6

import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as Set
import Data.List (foldl1')
import Data.List.NonEmpty qualified as NE
import Relude.Unsafe (fromJust)
import Text.Megaparsec (parse)
import Text.Megaparsec.Char (char)
import Text.Megaparsec.Char.Lexer (decimal)

import Advent (Parser, Solution, lexeme)

type TangledLights = [(Int, [Int])]
type UntangledLights = HashMap Int [Int]

parser :: Parser TangledLights
parser = some $ lexeme ((,) <$> decimal <* char '-' <*> some (decimal <* optional (char ',')))

untangle :: TangledLights -> UntangledLights
untangle =
  foldl' (\g (k, v) -> Map.insertWith (<>) k [v] g) Map.empty
    . concat
    . concatMap (\(a, bs) -> [[(a, b), (b, a)] | b <- bs])

corners :: UntangledLights -> [Int]
corners = map fst . filter ((== 2) . length . snd) . Map.toList

stepsToCenter :: UntangledLights -> Int
stepsToCenter = subtract 1 . floor @Double . sqrt . fromIntegral . length . Map.toList

findCenter :: UntangledLights -> Int
findCenter g = head . NE.fromList . Set.toList . foldl1' Set.intersection . map (go Set.empty Set.empty . one . (,0)) . corners $ g
 where
  go seen found queue = case nonEmpty queue of
    Nothing -> found
    Just ((current, step) :| next) -> go seen' found' queue'
     where
      neighbors = filter (not . (`Set.member` seen)) . Map.lookupDefault [] current $ g
      seen' = Set.unions [seen, one current, Set.fromList neighbors]
      found' = if step == stepsToCenter g then Set.insert current found else found
      queue' = (next <>) . map (,step + 1) $ neighbors

findDist :: UntangledLights -> Int -> Int -> Int
findDist g a b = go Set.empty [(a, 0)]
 where
  go seen queue = case nonEmpty queue of
    Nothing -> 0
    Just ((current, step) :| _) | current == b -> step
    Just ((current, step) :| next) -> go seen' queue'
     where
      neighbors = filter (not . (`Set.member` seen)) . Map.lookupDefault [] current $ g
      seen' = Set.unions [seen, one current, Set.fromList neighbors]
      queue' = (next <>) . map (,step + 1) $ neighbors

findCoord :: [(Int, (Int, Int))] -> Int -> UntangledLights -> [(Int, Int)]
findCoord known a g = [(xa, ya) | xa <- [0 .. 100], ya <- [0 .. 100], predicate (xa, ya)]
 where
  predicate =
    foldl' (\p (n, (x, y)) -> liftA2 (&&) p (\(xa, ya) -> findDist g n a == abs (xa - x) + abs (ya - y))) (const True) known

searchCoord :: [(Int, (Int, Int))] -> Int -> UntangledLights -> (Int, Int)
searchCoord known target g
  | length known < 4 = case findCoord known target g of
      [] -> searchCoord known (target + 1) g
      [coord] -> searchCoord ((target, coord) : known) (target + 1) g
      _ -> searchCoord known (target + 1) g
  | otherwise = fromJust . viaNonEmpty head . findCoord known 2026 $ g

solution1 :: Solution Int
solution1 input = findCenter . untangle <$> parse parser "" input

solution2 :: Solution (Int, Int)
solution2 input = searchCoord [(1, p1), (2, p2), (3, p3)] 4 . untangle <$> parse parser "" input
 where
  p1 = (47, 30)
  p2 = (29, 59)
  p3 = (56, 35)
