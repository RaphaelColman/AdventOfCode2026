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
import Common.BinaryUtils (pad0)
import Control.Monad (guard)
import Data.Bits (Bits (testBit))
import Data.Foldable (Foldable (foldl'))
import Data.Function ((&))
import Data.Functor (($>))
import Data.List (nub, sort)
import Data.Set as S (Set, empty, fromList, intersection, member, notMember, singleton, toList, union)
import Numeric (showOct)
import Text.Parser.Char (CharParsing (string), char)
import qualified Text.Show as Text
import Text.Trifecta (Parser, brackets, choice, integer, parseString, some, token, try)

aoc5 :: IO ()
aoc5 = do
  printSolutions 5 $ MkAoCSolution parseInput part1
  printSolutions 5 $ MkAoCSolution parseInput part2

part1 :: [Button] -> Integer
part1 = solve

part2 :: [Button] -> Integer
part2 buttons = sum $ findAllPossibleNumbers buttons

data Button
  = Append Integer
  | Multiply Integer
  | Divide Integer
  | Replace Integer Integer
  | Oct
  | Bksp
  deriving (Show, Eq, Ord)

parseInput :: Parser [Button]
parseInput = some $ choice $ map try [parseAppend, parseMultiply, parseDivide, parseReplace, parseOct, parseBksp]
 where
  parseAppend = Append <$> brackets integer
  parseMultiply = Multiply <$> brackets (char '*' *> integer)
  parseDivide = Divide <$> brackets (char '/' *> integer)
  parseReplace = brackets $ do
    from <- integer <* string "->"
    Replace from <$> integer
  parseOct = Oct <$ brackets (string "oct")
  parseBksp = Bksp <$ brackets (string "bksp")

solve buttons = sum $ nub solution
 where
  combos = variateRep 3 buttons
  solution = map (applyButtons 0) combos

-- Make this take a char instead?
append :: Integer -> Integer -> Integer
append a b
  | a == 0 = b
  | otherwise = read $ show a ++ show b

replace :: Integer -> (Char, Char) -> Integer
replace a (from, to) = read $ rpl (show a)
 where
  rpl = map (\c -> if c == from then to else c)

oct :: Integer -> Integer
oct a = read $ showOct a ""

bksp :: Integer -> Integer
bksp a = case show a of
  [c] -> 0
  xs -> read $ take (length xs - 1) xs

applyButton :: Integer -> Button -> Integer
applyButton input button = case button of
  Append n -> append input n
  Multiply n -> input * n
  Divide n -> input `div` n
  Replace a b -> replace input (integerToChar a, integerToChar b)
  Oct -> oct input
  Bksp -> bksp input

applyButtons :: Integer -> [Button] -> Integer
applyButtons input = foldl' applyButton 0

pressAllButtons :: [Integer] -> [Button] -> S.Set Integer -> [Integer]
pressAllButtons current btns found = do
  n <- current
  result <- map (applyButton n) btns
  guard (result `S.notMember` found)
  guard $ not $ over4Digits result
  pure result
 where
  over4Digits :: Integer -> Bool
  over4Digits = (> 4) . length . show

findAllPossibleNumbers :: [Button] -> [Integer]
findAllPossibleNumbers btns = go [0] S.empty
 where
  go :: [Integer] -> S.Set Integer -> [Integer]
  go [] found = S.toList found
  go current found =
    let pressed = pressAllButtons current btns found
     in go pressed (S.union (S.fromList pressed) found)

-- If we just left it as a char as parse time then we wouldn't need this at all
integerToChar :: Integer -> Char
integerToChar i = case i of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  _ -> error "Integer is more than one digit"
