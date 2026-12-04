module Solutions.Day4 (
  aoc4,
) where

import Combinatorics (variateRep)
import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.FunctorUtils (fmap2)
import Control.Monad (zipWithM)
import Data.Foldable (foldlM)
import Data.List (find, inits)
import Data.List.Split (chunksOf)
import Data.Maybe (isJust, mapMaybe)
import Safe (headMay)
import Text.Parser.Char (oneOf)
import Text.Parser.Combinators (some)
import Text.Trifecta (CharParsing (..), Parser, TokenParsing (token))

aoc4 :: IO ()
aoc4 = do
  printSolutions 4 $ MkAoCSolution parseInput part1
  printSolutions 4 $ MkAoCSolution parseInput part2

type Barcode = String

parseInput :: Parser [Barcode]
parseInput = some $ token $ some $ oneOf "roygbv?"

part1 :: [Barcode] -> Maybe Int
part1 barcodes = do
  instructions <- traverse findShortestInstructions barcodes
  pure $ sum $ map length instructions

part2 :: [Barcode] -> Maybe Int
part2 barcodes = length <$> findShortestInstructions longBarcode
 where
  longBarcode = concat barcodes

findShortestInstructions :: Barcode -> Maybe String
findShortestInstructions barcode = do
  headMay $ mapMaybe (`testInstruction` barcode) candidates 
 where
  candidates = (tail . inits) barcode

compareChunk :: String -> String -> Maybe String
compareChunk instr chunk = do
  let (i, rest) = splitAt (length chunk) instr -- When we're at the end of the barcode the chunk we are comparing might be smaller than the instructions
  result <- zipWithM compareChar instr chunk
  pure $ result ++ rest
 where
  compareChar i c
    | c == '?' || i == c = Just i -- Barcode was variable or they matched
    | i == '?' = Just c -- Instruction was variable but this bit of the barcode wasn't. Lock it to that character
    | otherwise = Nothing

testInstruction :: String -> Barcode -> Maybe String
testInstruction instr barcode = foldlM compareChunk instr chunks
 where
  chunks = chunksOf (length instr) barcode
