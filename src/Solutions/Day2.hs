module Solutions.Day2 (
  aoc2,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Data.Foldable (foldl')
import Debug.Trace (traceShow)
import Text.Parser.Char (CharParsing (anyChar), letter)
import Text.Trifecta (Parser, some)

aoc2 :: IO ()
aoc2 = do
  printSolutions 2 $ MkAoCSolution parseInput part1

-- printSolutions 2 $ MkAoCSolution parseInput part2

parseInput :: Parser Program
parseInput = some letter

part1 :: Program -> Integer
part1 = solve
 where
  st = MkState waypoints 0

-- part2 :: String -> String
-- part2 = undefined

waypoints :: String
waypoints = cycle "roygbv"

type Program = String

data State = MkState
  { _waypoints :: String
  , _total :: Integer
  }
  deriving (Ord, Eq)

step' :: State -> Char -> State
step' st@(MkState path total) wp = MkState ('x' : tail remaining) (total + toInteger (length travelled)) --set the current position to x so we know to find the next waypoint of that type
 where
  (travelled, remaining) = break (== wp) path

solve :: Program -> Integer
solve = _total . foldl' step' initialState
 where
  initialState = MkState ('x' : tail waypoints) 0

instance Show State where
  show (MkState wp total) = show (sample, total)
   where
    sample = take 10 wp
