module Solutions.Day5 (
  aoc5,
  part1,
  part2,
  Button (Bksp, Append, Multiply, Divide, Replace, Oct),
) where

import Combinatorics (variate, variateRep)
import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Control.Monad (guard)
import Data.Foldable (Foldable (foldl'))
import Data.Function ((&))
import Data.Functor (($>))
import Data.List (nub, sort)
import Data.Set as S (Set, empty, fromList, intersection, member, notMember, singleton, toList, union)
import Numeric (showOct)
import Text.Parser.Char (CharParsing (string), char, digit)
import Text.Trifecta (CharParsing (..), Parser, brackets, choice, integer, parseString, some, token, try)

aoc5 :: IO ()
aoc5 = do
  printSolutions 5 $ MkAoCSolution parseInput part1
  printSolutions 5 $ MkAoCSolution parseInput part2

part1 :: [Button] -> Integer
part1 buttons = sum $ nub $ map (applyButtons 0) combos
 where
  combos = variateRep 3 buttons

part2 :: [Button] -> Integer
part2 buttons = sum $ findAllPossibleNumbers buttons

data Button = Append Char | Multiply Integer | Divide Integer | Replace Char Char | Oct | Bksp deriving (Show, Eq, Ord)

parseInput :: Parser [Button]
parseInput = some $ choice $ map try [parseAppend, parseMultiply, parseDivide, parseReplace, parseOct, parseBksp]
 where
  parseAppend = Append <$> brackets digit
  parseMultiply = Multiply <$> brackets (char '*' *> integer)
  parseDivide = Divide <$> brackets (char '/' *> integer)
  parseReplace = brackets $ do
    from <- digit <* string "->"
    Replace from <$> digit
  parseOct = Oct <$ brackets (string "oct")
  parseBksp = Bksp <$ brackets (string "bksp")

-- Make this take a char instead?
append :: Integer -> Char -> Integer
append input c
  | input == 0 = read [c]
  | otherwise = read $ show input ++ [c]

replace :: Integer -> (Char, Char) -> Integer
replace a (from, to) =
  show a
    & map (\c -> if c == from then to else c)
    & read

bksp :: Integer -> Integer
bksp a = case show a of
  [c] -> 0
  xs -> read $ take (length xs - 1) xs

applyButton :: Integer -> Button -> Integer
applyButton input button = case button of
  Append n -> append input n
  Multiply n -> input * n
  Divide n -> input `div` n
  Replace a b -> replace input (a, b)
  Oct -> read $ showOct input ""
  Bksp -> bksp input

applyButtons :: Integer -> [Button] -> Integer
applyButtons input = foldl' applyButton 0

findAllPossibleNumbers :: [Button] -> [Integer]
findAllPossibleNumbers btns = go [0] S.empty
 where
  go [] found = S.toList found -- Base case. Didn't find any new numbers so we've finished
  go current found =
    let pressed = step current btns found
     in go pressed (S.union (S.fromList pressed) found)
  step current btns found = do
    n <- current
    result <- map (applyButton n) btns
    guard (result `S.notMember` found)
    guard $ ((<= 4) . length . show) result
    pure result
