module Solutions.Y2026.Day07 (solution1, solution2) where

-- https://adventofcode.com/2026/day/7

import Data.HashMap.Strict qualified as Map
import Relude.Unsafe (fromJust)
import Text.Megaparsec (parse, try)
import Text.Megaparsec.Char (char, letterChar, string)
import Text.Megaparsec.Char.Lexer (decimal, signed)

import Advent (Parser, Solution, lexeme, spaceConsumer)

type Id = Text
type Coord = (Int, Int)
data Instr = At Coord | Relative Coord Id | Between Id Id | Extend Id Id deriving (Show, Eq)

type DumbInstructions = HashMap Id Instr
type Instructions = HashMap Id [Instr]

parser :: Parser [(Id, Instr)]
parser = some (lexeme pInstr)
 where
  pId = lexeme $ toText <$> some letterChar
  pInt = signed spaceConsumer decimal
  pCoord = lexeme $ (,) <$> pInt <* char ',' <*> pInt
  pAt = (,) <$> pId <* lexeme (string "is at") <*> (At <$> pCoord)
  pRel = (,) <$> pId <* lexeme (string "is") <*> (Relative <$> pCoord <* lexeme (string "from") <*> pId)
  pBet = (,) <$> pId <* lexeme (string "is between") <*> (Between <$> pId <* lexeme (string "and") <*> pId)
  pInstr = try pAt <|> try pRel <|> pBet

mkMap :: [(Id, Instr)] -> Instructions
mkMap = foldl' (\m (i, inst) -> Map.insertWith (<>) i [inst] m) Map.empty

-- fillRelatives :: Instructions -> Instructions
-- fillRelatives insts = Map.fromList . concatMap relatives . Map.toList
--  where
--   relatives = \case
--     orig@(idA, Relative (x, y) idB) -> [orig, (idB, Relative (negate x, negate y) idA)]
--     orig@(idA, Between idB idC) -> [orig, (idB, Extend idA idB), (idC, Extend idA idC)]
--     instr -> [instr]

findId :: Id -> DumbInstructions -> Coord
findId t insts = case fromJust $ Map.lookup t insts of
  At coord -> coord
  Relative (x, y) from -> bimap (+ x) (+ y) . findId from $ insts
  Between a b -> between <$> findId a <*> findId b $ insts
   where
    between (x1, y1) (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)
  Extend middle end -> extend <$> findId middle <*> findId end $ insts
   where
    extend (xMid, yMid) (xEnd, yEnd) = (xMid - (xEnd - xMid), yMid - (yEnd - yMid))

solution1 :: Solution Coord
solution1 input = findId "SHOVEL" . Map.fromList <$> parse parser "" input

solution2 :: Solution [(Id, [Instr])]
solution2 input = map traceShowId . Map.toList . mkMap <$> parse parser "" input
