module Solutions.Day2 (
  aoc2,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Data.Foldable (foldl')
import Debug.Trace (traceShow, trace)
import Text.Parser.Char (CharParsing (anyChar), letter)
import Text.Trifecta (Parser, some)
import Data.Map as M (fromList, (!), (!?), findWithDefault)
import Data.List (sortBy)
import Common.ListUtils (freqs)

aoc2 :: IO ()
aoc2 = do
  printSolutions 2 $ MkAoCSolution parseInput part1
  printSolutions 2 $ MkAoCSolution parseInput part2

parseInput :: Parser Program
parseInput = some letter

part1 :: Program -> Integer
part1 = solve
 where
  st = MkState waypoints 0

part2 :: Program -> Integer
part2 = solve . sortProgram

waypoints :: String
waypoints = cycle "roygbv"

type Program = String

data State = MkState
  { _waypoints :: String
  , _total :: Integer
  }
  deriving (Ord, Eq)

step :: State -> Char -> State
step st@(MkState path total) wp = MkState ('x' : tail remaining) (total + toInteger (length travelled)) --set the current position to x so we know to find the next waypoint of that type
 where
  (travelled, remaining) = break (== wp) path

solve :: Program -> Integer
solve = _total . foldl' step initialState
 where
  initialState = MkState ('x' : tail waypoints) 0
--
-- You don't need to actually calculate what would be the best letter at each step.
-- The best bath will always involve picking all the r's, then v's and so on (provided there is at least 1 r in the initial program)
sortProgram :: String -> String
sortProgram program = do
  c <- "rvbgyo"
  let count = M.findWithDefault 0 c $ freqs program
  replicate count c
