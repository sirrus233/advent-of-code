module Solutions.Y2026.Day06 (solution1, solution2) where

-- https://adventofcode.com/2026/day/6

import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as Set
import Data.List (foldl1')
import Data.List.NonEmpty qualified as NE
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
  goal = stepsToCenter g

  go seen found queue = case nonEmpty queue of
    Nothing -> found
    Just ((current, step) :| next) -> go seen' found' queue'
     where
      neighbors = filter (not . (`Set.member` seen)) . Map.lookupDefault [] current $ g
      seen' = Set.unions [seen, one current, Set.fromList neighbors]
      found' = if step == goal then Set.insert current found else found
      queue' = (next <>) . map (,step + 1) $ neighbors

solution1 :: Solution Int
solution1 input = findCenter . untangle <$> parse parser "" input

solution2 :: Solution Int
solution2 input = 0 <$ parse parser "" input
