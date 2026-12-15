{-# LANGUAGE NegativeLiterals #-}

module Solutions.Day7 (
  aoc7,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolutionIO),
  printSolutions,
 )
import Common.Geometry (Point)
import Control.Lens ((^.))
import Control.Monad.Trans.Maybe (MaybeT (MaybeT), runMaybeT)
import Data.Foldable (Foldable (toList))
import Data.Function ((&))
import Data.List (sort)
import Data.List.Extra (nub)
import qualified Data.Map as M
import Data.Ratio ((%))
import qualified Data.Sequence as Seq
import qualified Data.Set as S
import Linear.V2 (V2 (V2), _x, _y)
import Math.LinearEquationSolver (Solver (Z3), solveRationalLinearEqs)
import Text.Parser.Combinators (choice, some)
import Text.Trifecta (CharParsing (string), Parser, Parsing (try), TokenParsing (token), commaSep, integer, upper)

aoc7 :: IO ()
aoc7 = do
  printSolutions 7 $ MkAoCSolutionIO parseInput part1
  printSolutions 7 $ MkAoCSolutionIO parseInput part2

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

part1 :: [ClueLine] -> IO (Maybe (Rational, Rational))
part1 = solve "SHOVEL"

part2 :: [ClueLine] -> IO (Maybe (Rational, Rational))
part2 = solve "X"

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

solve :: String -> [ClueLine] -> IO (Maybe (Rational, Rational))
solve key clueLines = do
  runMaybeT $ do
    x <- solve' key (^. _x) clueLines
    lift $ 
      print "hello"
    y <- solve' key (^. _y) clueLines
    pure (x, y)

solve' :: String -> (Point -> Int) -> [ClueLine] -> MaybeT IO Rational
solve' key getter clueLines = do
  let variableIndexes = makeColumnMap clueLines
  let rowSize = length (M.keys variableIndexes)
  let (coeffs, results) = foldr (convertToRow variableIndexes rowSize getter) ([], []) clueLines
  solved <- MaybeT $ solveRationalLinearEqs Z3 coeffs results
  pure $ solved !! (variableIndexes M.! key)

convertToRow :: M.Map String Int -> Int -> (Point -> Int) -> ClueLine -> MatrixEquation -> MatrixEquation
convertToRow columns rowSize getter (ClueLine var clue) (coefficents, resultVector) = case clue of
  AtClue pt ->
    let coeffs = initialCoefficientRow & Seq.update column 1 & toList
        result = toRational (pt ^. _x)
     in (coeffs : coefficents, toRational (getter pt) : resultVector)
  FromClue pt other ->
    let coeffs = initialCoefficientRow & Seq.update column 1 & Seq.update (columns M.! other) -1 & toList
        result = toRational (pt ^. _x)
     in (coeffs : coefficents, toRational (getter pt) : resultVector)
  BetweenClue other1 other2 ->
    let coeffs = initialCoefficientRow & Seq.update column 1 & Seq.update other1Col (-1 % 2) & Seq.update other2Col (-1 % 2) & toList
        other1Col = columns M.! other1
        other2Col = columns M.! other2
     in (coeffs : coefficents, 0 : resultVector)
 where
  column = columns M.! var
  initialCoefficientRow = Seq.fromFunction rowSize (const 0)
