module Solutions.Y2026.Day07 (solution1, solution2) where

-- https://adventofcode.com/2026/day/7

import Data.HashMap.Strict qualified as Map
import Data.Tuple.Extra (both)
import Data.Vector ((!), (//))
import Data.Vector qualified as V
import Text.Megaparsec (parse, try)
import Text.Megaparsec.Char (char, letterChar, string)
import Text.Megaparsec.Char.Lexer (decimal, signed)

import Advent (Matrix, Parser, Solution, gaussJordan, lexeme, spaceConsumer)

type Id = Text
type Coord = (Ratio Integer, Ratio Integer)
data Instr = At Coord | Relative Coord Id | Between Id Id deriving (Eq, Ord, Show)
type Instructions = [(Id, Instr)]
type IdMap = HashMap Id Int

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

mkIdMap :: Instructions -> IdMap
mkIdMap = Map.fromList . flip zip [0 ..] . sort . ordNub . concatMap (uncurry toIds)
 where
  toIds i inst = case inst of
    At _ -> [i]
    Relative _ from -> [i, from]
    Between a b -> [i, a, b]

mkMatrix :: IdMap -> (Coord -> Ratio Integer) -> Instructions -> Matrix
mkMatrix ids f = V.fromList . map (uncurry mkRow)
 where
  lastCol = length ids
  initRow = V.replicate (lastCol + 1) 0
  mkRow i inst =
    initRow // case inst of
      At c -> [(ids Map.! i, 1), (lastCol, f c)]
      Relative c from -> [(ids Map.! i, 1), (ids Map.! from, -1), (lastCol, f c)]
      Between a b -> [(ids Map.! a, 1), (ids Map.! i, -2), (ids Map.! b, 1), (lastCol, 0)]

findTreasure :: Id -> Instructions -> (Int, Int)
findTreasure treasure insts = both round (getCoord xMatrix, getCoord yMatrix)
 where
  ids = mkIdMap insts
  xMatrix = gaussJordan . mkMatrix ids fst $ insts
  yMatrix = gaussJordan . mkMatrix ids snd $ insts
  getCoord = V.last . V.head . V.filter ((== 1) . (! (ids Map.! treasure)))

solution1 :: Solution (Int, Int)
solution1 input = findTreasure "SHOVEL" <$> parse parser "" input

solution2 :: Solution (Int, Int)
solution2 input = findTreasure "X" <$> parse parser "" input
