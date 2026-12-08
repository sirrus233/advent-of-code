module Solutions.Y2026.Day07 (solution1, solution2) where

-- https://adventofcode.com/2026/day/7

import Data.HashMap.Strict qualified as Map
import Relude.Extra (bimapF)
import Relude.Unsafe (fromJust)
import Text.Megaparsec (parse, try)
import Text.Megaparsec.Char (char, letterChar, string)
import Text.Megaparsec.Char.Lexer (decimal, signed)

import Advent (Parser, Solution, lexeme, spaceConsumer)

type Id = Text
type Coord = (Int, Int)
data Instr = At Coord | Relative Coord Id | Between Id Id | Extend Id Id deriving (Show, Eq)
type Instructions = [(Id, Instr)]

parser :: Parser Instructions
parser = some (lexeme pInstr)
 where
  pId = lexeme $ toText <$> some letterChar
  pInt = signed spaceConsumer decimal
  pCoord = lexeme $ (,) <$> pInt <* char ',' <*> pInt
  pAt = (,) <$> pId <* lexeme (string "is at") <*> (At <$> pCoord)
  pRel = (,) <$> pId <* lexeme (string "is") <*> (Relative <$> pCoord <* lexeme (string "from") <*> pId)
  pBet = (,) <$> pId <* lexeme (string "is between") <*> (Between <$> pId <* lexeme (string "and") <*> pId)
  pInstr = try pAt <|> try pRel <|> pBet

fillRelatives :: Instructions -> Instructions
fillRelatives = concatMap relatives
 where
  relatives = \case
    orig@(idA, Relative (x, y) idB) -> [orig, (idB, Relative (negate x, negate y) idA)]
    orig@(idA, Between idB idC) -> [orig, (idB, Extend idA idC), (idC, Extend idA idB)]
    instr -> [instr]

reduceInstructions :: Id -> Instructions -> HashMap Id Coord
reduceInstructions target = go Map.empty
 where
  go known is
    | Map.member target known = known
    | otherwise = go known' (filter (\(i, _) -> not $ Map.member i known') is)
   where
    known' = Map.union known . Map.fromList . mapMaybe (uncurry $ findCoord known) $ is

findCoord :: HashMap Id Coord -> Id -> Instr -> Maybe (Id, Coord)
findCoord known target instr =
  (target,) <$> case instr of
    At coord -> Just coord
    Relative (x, y) from -> bimapF (+ x) (+ y) . Map.lookup from $ known
    Between a b -> between <$> Map.lookup a known <*> Map.lookup b known
     where
      between (x1, y1) (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)
    Extend middle end -> extend <$> Map.lookup middle known <*> Map.lookup end known
     where
      extend (xMid, yMid) (xEnd, yEnd) = (xMid - (xEnd - xMid), yMid - (yEnd - yMid))

solution1 :: Solution Coord
solution1 input = fromJust . Map.lookup "SHOVEL" . reduceInstructions "SHOVEL" . fillRelatives <$> parse parser "" input

solution2 :: Solution Coord
solution2 input = fromJust . Map.lookup "X" . reduceInstructions "X" . fillRelatives <$> parse parser "" input
