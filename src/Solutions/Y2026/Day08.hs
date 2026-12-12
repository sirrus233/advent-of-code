module Solutions.Y2026.Day08 (solution1, solution2) where

-- https://adventofcode.com/2026/day/8

import Data.Tuple.Extra (uncurry3)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Text.Megaparsec (parse)
import Text.Megaparsec.Char (letterChar, string)
import Text.Megaparsec.Char.Lexer (decimal)

import Advent (Parser, Solution, lexeme)

parser :: Parser (Vector Char, Integer, Integer)
parser = (,,) <$> pSeed <*> pStart <*> pLength
 where
  pSeed = V.fromList <$> (lexeme (string "Seed:") *> lexeme (some letterChar))
  pStart = lexeme (string "Password start:") *> lexeme decimal
  pLength = lexeme (string "Password length:") *> lexeme decimal

(^.) :: (Num a) => a -> Integer -> a
(^.) = (^)

vTake :: Integer -> Vector a -> Vector a
vTake n = V.take (fromIntegral n)

vDrop :: Integer -> Vector a -> Vector a
vDrop n = V.drop (fromIntegral n)

genPassword :: Integer -> Vector Char -> Vector Char
genPassword n = go 1
 where
  go m p
    | m == n = p
    | otherwise = go (m + 1) $ p <> (V.reverse . vTake m . vDrop (m - 1) $ p)

crackPassword :: Integer -> Vector Char -> Integer -> Integer -> Vector Char
crackPassword offset seed start pwdLen = a <> b
 where
  seedLength = fromIntegral . length $ seed
  stepByLength k = ceiling @Double $ 0.5 + sqrt (0.25 - 2 * fromIntegral (seedLength - k))
  lengthByStep n = round @Double $ 0.5 * n' ^. 2 - 0.5 * n' + fromIntegral seedLength
   where
    n' = fromIntegral n
  start' = offset + start
  finalStep = stepByLength $ start' + pwdLen - 1
  neededStep = stepByLength $ 2 * finalStep - 3
  pwdSeq = genPassword neededStep seed
  alreadyHad = lengthByStep (finalStep - 1) - start' + 1
  stillNeedDrop = if alreadyHad < 0 then abs alreadyHad else 0
  stillNeed = pwdLen - max 0 alreadyHad
  a = V.reverse . vTake alreadyHad . vDrop (finalStep - 3) $ pwdSeq
  b = vTake stillNeed . vDrop stillNeedDrop . V.reverse . vTake (finalStep - 1) . vDrop (finalStep - 2) $ pwdSeq

solution1 :: Solution String
solution1 input = toList . uncurry3 (crackPassword 0) <$> parse parser "" input

solution2 :: Solution String
solution2 input = toList . uncurry3 (crackPassword $ 10 ^. 14) <$> parse parser "" input
