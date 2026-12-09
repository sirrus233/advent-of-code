module Solutions.Y2026.Day07 (solution1, solution2) where

-- https://adventofcode.com/2026/day/7

import Data.HashMap.Strict qualified as Map
import Data.List (elemIndex, find, findIndex, findIndices)
import Data.List.NonEmpty qualified as NE
import Data.Vector (Vector, (!), (//))
import Data.Vector qualified as V
import Relude.Extra (bimapF)
import Relude.Unsafe (fromJust, (!!))
import Text.Megaparsec (parse, try)
import Text.Megaparsec.Char (char, letterChar, string)
import Text.Megaparsec.Char.Lexer (decimal, signed)

import Advent (Parser, Solution, lexeme, spaceConsumer)

type Id = Text
type Coord = (Int, Int)
type Chain = [Id]
data Instr = At Coord | Relative Coord Id | Colinear Chain deriving (Eq, Ord, Show)
type Instructions = [(Id, Instr)]

parser :: Parser Instructions
parser = some (lexeme pInstr)
 where
  pId = lexeme $ toText <$> some letterChar
  pInt = signed spaceConsumer decimal
  pCoord = lexeme $ (,) <$> pInt <* char ',' <*> pInt
  pAt = (,) <$> pId <* lexeme (string "is at") <*> (At <$> pCoord)
  pRel = (,) <$> pId <* lexeme (string "is") <*> (Relative <$> pCoord <* lexeme (string "from") <*> pId)
  pBet = (\b a c -> (b, Colinear [a, b, c])) <$> pId <* lexeme (string "is between") <*> pId <* lexeme (string "and") <*> pId
  pInstr = try pAt <|> try pRel <|> pBet

type Matrix = Vector (Vector Rational)

gaussElim :: Matrix -> Matrix
gaussElim initMtx = go 0 0 initMtx
 where
  m = length initMtx
  n = length (V.head initMtx) - 1

  go h k mtx
    | h >= m || k >= n = mtx
    | otherwise =
        case find (\i -> mtx ! i ! k /= 0) ([h .. m - 1] :: [Int]) of
          Nothing -> go h (k + 1) mtx
          Just pRowIdx -> go (h + 1) (k + 1) $ mtx' // zip is (map (scaleRow mtx' h k) is)
           where
            mtx' = mtx // [(h, mtx ! pRowIdx), (pRowIdx, mtx ! h)]
            is = [h + 1 .. m - 1]

  scaleRow mtx h k i = mtx ! i // zip js (map v js)
   where
    f = (mtx ! i ! k) / (mtx ! h ! k)
    js = [k .. n]
    v j = (mtx ! i ! j) - f * (mtx ! h ! j)

-- reduce h k mtx
--   | h >= m || k >= n = mtx
--   | otherwise = do
--      mtx ! h

-- Divide each row h (including answer column) by its first non-zero value (the pivot)
-- For each column k after the pivot, subtract some scaled version of the next column down to get 0

mergeColinear :: Instructions -> Chain -> Chain
mergeColinear insts chain
  | chain == chain' = chain'
  | otherwise = mergeColinear insts chain'
 where
  colinears = concatMap ((\case Colinear ids -> [ids]; _ -> []) . snd) insts
  (frontA, frontB) = (,) <$> (!! 0) <*> (!! 1) $ take 2 chain
  (backC, backB) = (,) <$> (!! 0) <*> (!! 1) $ take 2 . reverse $ chain
  isFrontLink = \case
    [z, a, b] | a == frontA && b == frontB -> [z]
    [b, a, z] | b == frontB && a == frontA -> [z]
    _ -> []
  isBackLink = \case
    [b, c, d] | b == backB && c == backC -> [d]
    [d, c, b] | c == backC && b == backB -> [d]
    _ -> []
  chainF = take 1 . concatMap (isFrontLink . take 3) $ colinears
  chainB = take 1 . concatMap (isBackLink . take 3 . reverse) $ colinears
  chain' = chainF <> chain <> chainB

fillRelatives :: Instructions -> Instructions
fillRelatives insts = ordNub . concatMap relatives $ insts
 where
  relatives = \case
    orig@(idA, Relative (x, y) idB) -> [orig, (idB, Relative (negate x, negate y) idA)]
    (_, Colinear chain) -> let chain' = mergeColinear insts chain in map (,Colinear chain') chain'
    instr -> [instr]

reduceInstructions :: Id -> Instructions -> HashMap Id Coord
reduceInstructions target = go Map.empty
 where
  go known is
    | Map.member target known = known
    | otherwise = go known' . traceShowId $ (filter (\(i, _) -> not $ Map.member i known') is)
   where
    known' = Map.union known . Map.fromList . mapMaybe (uncurry $ findCoord known) $ is

findCoord :: HashMap Id Coord -> Id -> Instr -> Maybe (Id, Coord)
findCoord known target instr =
  (target,) <$> case instr of
    At coord -> Just coord
    Relative (x, y) from -> bimapF (+ x) (+ y) . Map.lookup from $ known
    Colinear chain -> case idxs of
      (a : b : _) -> do
        (x1, y1) <- coords !! a
        (x2, y2) <- coords !! b
        let d = b - a
            (dx, dy) = (abs (x2 - x1) `div` d, abs (y2 - y1) `div` d)
        targetIdx <- elemIndex target chain
        pure (x1 + (targetIdx - a) * dx, y1 + (targetIdx - a) * dy)
      _ -> Nothing
     where
      (idxs, coords) = (,) <$> findIndices isJust <*> id $ map (`Map.lookup` known) chain

solution1 :: Solution Coord
solution1 input = fromJust . Map.lookup "SHOVEL" . reduceInstructions "SHOVEL" . fillRelatives <$> parse parser "" input

solution2 :: Solution Matrix
solution2 input =
  traceShowWith ((fmap . fmap . fmap) realToFrac) $
    gaussElim [[2, 1, -1, 8], [-3, -1, 2, -11], [-2, 1, 2, -3]]
      <$ parse parser "" input

-- solution2 :: Solution Coord
-- solution2 input = fromJust . Map.lookup "X" . reduceInstructions "X" . fillRelatives <$> parse parser "" input
