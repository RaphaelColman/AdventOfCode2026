module Solutions.Day4 (
  aoc4,
) where

import Combinatorics (variateRep)
import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Data.Function ((&))
import Data.List (find, nub)
import Data.List as L (length)
import Data.Maybe (mapMaybe)
import Text.Parser.Char (oneOf)
import Text.Parser.Combinators (some)
import Text.Trifecta (CharParsing (..), Parser, TokenParsing (token))

aoc4 :: IO ()
aoc4 = do
  printSolutions 4 $ MkAoCSolution parseInput part1

-- printSolutions 4 $ MkAoCSolution parseInput part2

type Barcode = String

parseInput :: Parser [Barcode]
parseInput = some $ token $ some $ oneOf "roygbv?"

part1 = solve

part2 :: String -> String
part2 = id

testInstructions :: String -> Barcode -> Bool
testInstructions instr barcode =
  instr
    & cycle
    & take (length barcode)
    & compare
 where
  compare :: String -> Bool
  compare printed = and $ zipWith (\c1 c2 -> c2 == '?' || c1 == c2) printed barcode

generateCandidates :: Barcode -> [String]
generateCandidates barcode = do
  ln <- [1 .. (length barcode)]
  let nb = nub barcode
  case nb of
    "?" -> pure "r"
    _ -> variateRep ln nb

solve :: [Barcode] -> Int
solve = sum <$> mapMaybe findShortestInstructions

findShortestInstructions :: Barcode -> Maybe Int
findShortestInstructions barcode = length <$> find test (generateCandidates barcode)
 where
  test = flip testInstructions barcode
