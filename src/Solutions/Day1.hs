module Solutions.Day1
  ( aoc1,
  )
where

import Common.AoCSolutions
  ( AoCSolution (MkAoCSolution),
    printSolutions,
    printTestSolutions,
  )
import Common.ListUtils (freqs, window2, window3)
import Data.List (sortOn, tails)
import Data.Map as M (toList)
import Data.Ord (Down (Down))
import Text.Trifecta
  ( Parser,
    TokenParsing (token),
    integer,
    some,
  )

aoc1 :: IO ()
aoc1 = do
  printSolutions 1 $ MkAoCSolution parseInput part1
  printSolutions 1 $ MkAoCSolution parseInput part2

parseInput :: Parser [Integer]
parseInput = do
  some $ token integer

part1 :: [Integer] -> Integer
part1 = solve Down

part2 :: [Integer] -> Integer
part2 = solve id

solve :: (Ord o, Num n) => (n -> o) -> [Integer] -> Integer
solve n = product . map fst . take 3 . sortOn (n . snd) . M.toList . freqs
