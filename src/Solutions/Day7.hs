{-# LANGUAGE NegativeLiterals #-}

module Solutions.Day7 (
  aoc7,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution, MkAoCSolutionIO),
  printSolutions,
  printTestSolutions,
 )
import Common.Geometry (Point)
import qualified Common.SetUtils as SU
import Control.Lens ((^.))
import Data.Foldable (Foldable (toList), find)
import qualified Data.Foldable as Seq
import Data.Function ((&))
import Data.IntMap (IntMap)
import qualified Data.IntMap as IM
import Data.List (sort)
import Data.List.Extra (nub)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Data.Ratio ((%))
import qualified Data.Sequence as Seq
import qualified Data.Set as S
import Debug.Trace (traceShow, traceShowM)
import GHC.Base (divInt)
import Linear.V2 (V2 (V2), _x, _y)
import Math.LinearEquationSolver (Solver (Z3), solveRationalLinearEqs)
import Safe (headMay)
import Text.Parser.Combinators (choice, some)
import Text.Trifecta (CharParsing (string), Parser, Parsing (try), TokenParsing (token), alphaNum, commaSep, integer, upper)

aoc7 :: IO ()
aoc7 = do
  -- printSolutions 7 $ MkAoCSolution parseInput part1

  printTestSolutions 7 $ MkAoCSolutionIO parseInput part2

data Clue
  = AtClue Point
  | FromClue Point String
  | BetweenClue String String
  deriving (Eq, Show, Ord)

data ClueLine = ClueLine String Clue deriving (Eq, Show, Ord)

type ClueMap = M.Map String (S.Set Clue)

type MatrixEquation = ([[Rational]], [Rational])

parseInput :: Parser [ClueLine]
parseInput = some parseClueLine
 where
  parseClueLine = choice $ map (token . try) [parseAtClue, parseFromClue, parseBetweenClue] -- Could probably reduce some duplication in these parsers by moving the try down

parseAtClue :: Parser ClueLine
parseAtClue = do
  ref <- some upper
  string " is at "
  [x, y] <- commaSep integer
  pure $ ClueLine ref $ AtClue (V2 (fromInteger x) (fromInteger y))

parseFromClue :: Parser ClueLine
parseFromClue = do
  ref <- some upper
  string " is "
  [x, y] <- commaSep integer -- integer deals with + and -
  string "from "
  frm <- some upper
  pure $ ClueLine ref $ FromClue (V2 (fromInteger x) (fromInteger y)) frm

parseBetweenClue :: Parser ClueLine
parseBetweenClue = do
  ref <- some upper
  string " is between "
  a <- some upper
  string " and "
  b <- some upper
  pure $ ClueLine ref $ BetweenClue a b

part1 = M.lookup "SHOVEL" . buildLocationMap

part2 cls = solve "SHOVEL" cls
 where
  (coeffs, results) = convertToMatrix cls
  columnMap = makeColumnMap cls
  solved = solveRationalLinearEqs Z3 coeffs results

buildLocationMap :: [ClueLine] -> M.Map String Point
buildLocationMap cls = memo
 where
  memo =
    M.fromList $
      map
        ( \cl@(ClueLine ref clue) -> case clue of
            AtClue p -> (ref, p)
            FromClue v from -> (ref, (memo M.! from) + v)
            BetweenClue a b ->
              let p1 = memo M.! a
                  p2 = memo M.! b
               in (ref, between p1 p2)
        )
        cls

between :: Point -> Point -> Point
between p1 p2 = (+ p1) $ (`divInt` 2) <$> (p2 - p1)

-- | Ensure that each variable has a unique column in the matrix
makeColumnMap :: [ClueLine] -> M.Map String Int
makeColumnMap cls =
  cls
    & concatMap extractKeys
    & nub
    & sort
    & flip zip [0 ..]
    & M.fromList
 where
  extractKeys (ClueLine ref clue) = case clue of
    AtClue _ -> [ref]
    FromClue _ a -> [ref, a]
    BetweenClue a b -> [ref, a, b]

-- I could do this lazily. Will try in a later iteration
convertToMatrix :: [ClueLine] -> MatrixEquation
convertToMatrix clueLines = foldr (convertToRow variableIndexes rowSize) ([], []) clueLines
 where
  variableIndexes = makeColumnMap clueLines
  rowSize = length (M.keys variableIndexes) -- Working this out now so we don't recalculate it with every line

solve :: String -> [ClueLine] -> IO (Maybe Rational)
solve key clueLines = do
  let variableIndexes = makeColumnMap clueLines
  let rowSize = length (M.keys variableIndexes)
  let (coeffs, results) = foldr (convertToRow variableIndexes rowSize) ([], []) clueLines
  solved <- solveRationalLinearEqs Z3 coeffs results
  pure $ fmap (\ll -> ll !! (variableIndexes M.! key)) solved

convertToRow :: M.Map String Int -> Int -> ClueLine -> MatrixEquation -> MatrixEquation
convertToRow columns rowSize (ClueLine var clue) (coefficents, resultVector) = case clue of
  -- A is 10606 -> [[0,0,0,1,0,0...]] [10606] where we've put 1 in the A column
  AtClue pt ->
    let coeffs = initialCoefficientRow & Seq.update column 1 & toList
        result = toRational (pt ^. _x)
     in (coeffs : coefficents, toRational (pt ^. _x) : resultVector)
  FromClue pt other ->
    let coeffs = initialCoefficientRow & Seq.update column 1 & Seq.update (columns M.! other) -1 & toList
        result = toRational (pt ^. _x)
     in (coeffs : coefficents, toRational (pt ^. _x) : resultVector)
  BetweenClue other1 other2 ->
    let coeffs = initialCoefficientRow & Seq.update column 1 & Seq.update other1Col (-1 % 2) & Seq.update other2Col (-1 % 2) & toList
        other1Col = columns M.! other1
        other2Col = columns M.! other2
     in (coeffs : coefficents, 0 : resultVector)
 where
  column = columns M.! var
  initialCoefficientRow = Seq.fromFunction rowSize (const 0)
