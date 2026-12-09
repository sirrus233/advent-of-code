module Advent where

import Data.Vector (Vector, (!), (//))
import Data.Vector qualified as V
import Text.Megaparsec (ParseErrorBundle, ParsecT)
import Text.Megaparsec.Char (hspace1, space1)
import Text.Megaparsec.Char.Lexer qualified as L

type Year = Int

type Day = Int

type Problem = Int

type SolutionId = (Year, Day, Problem)

type Parser a = ParsecT Void Text Identity a

type Solution a = Text -> Either (ParseErrorBundle Text Void) a

data AnySolution = forall a. (Typeable a, Eq a, Show a) => AnySolution (Solution a)

dayString :: Day -> String
dayString d = if d < 10 then "0" <> show d else show d

getInputFilename :: SolutionId -> String
getInputFilename (y, d, _) = "data/" <> show y <> "/input" <> dayString d <> ".txt"

readInput :: SolutionId -> IO Text
readInput s = decodeUtf8 @Text <$> (readFileBS . getInputFilename $ s)

spaceConsumer :: Parser ()
spaceConsumer = L.space space1 empty empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme spaceConsumer

lexemeH :: Parser a -> Parser a
lexemeH = L.lexeme $ L.space hspace1 empty empty

symbol :: Text -> Parser Text
symbol = L.symbol spaceConsumer

applyN :: Int -> (a -> a) -> a -> a
applyN n f = foldr (.) id (replicate n f)

type Matrix = Vector (Vector Rational)

gaussJordan :: Matrix -> Matrix
gaussJordan initMtx = go 0 0 initMtx
 where
  m = length initMtx
  n = length (V.head initMtx) - 1

  go h k mtx
    | h >= m || k >= n = mtx
    | otherwise =
        case find (\i -> mtx ! i ! k /= 0) ([h .. m - 1] :: [Int]) of
          Nothing -> go h (k + 1) mtx
          Just pRowIdx -> go (h + 1) (k + 1) . V.imap scaleRows $ mtx'
           where
            mtx' = mtx // [(h, mtx ! pRowIdx), (pRowIdx, mtx ! h)]
            pivot = mtx' ! h
            scaleRows i row
              | i == h = V.map (/ row ! k) row
              | row ! k == 0 = row
              | otherwise = V.imap scale row
             where
              f = (row ! k) / (pivot ! k)
              scale j a
                | j < k = a
                | otherwise = a - f * (pivot ! j)
