module Solutions.Day6 (
  aoc6,
) where

import Algorithm.Search
import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Data.Function ((&))
import qualified Data.Map as M
import qualified Data.Set as S
import Text.Trifecta (Parser, char, commaSep, integer, some)
import Data.List (find)
import Control.Monad.Extra (findM)
import Control.Monad (join)

type Instruction = (Integer, [Integer])
type LightMap = M.Map Integer (S.Set Integer) -- Map of node to all of its children

data LightType = CORNER | EDGE | CENTRE deriving (Eq, Show, Ord, Enum)

aoc6 :: IO ()
aoc6 = do
  printSolutions 6 $ MkAoCSolution parseInput part1

-- printSolutions 6 $ MkAoCSolution parseInput part2

parseInput :: Parser [Instruction]
parseInput = some parseInstruction

parseInstruction :: Parser Instruction
parseInstruction = do
  from <- integer
  char '-'
  to <- commaSep integer
  pure (from, to)

part1 instructions = findCentre lm
 where
  lm = buildLightMap instructions
  corners = findCorners lm
  standard = findStandard lm

-- In the actual puzzle input: corners: (67,688,889,1017)
-- some standard pieces 1033,1034,1035,1036,1038,1039,1040,1041

buildLightMap :: [Instruction] -> LightMap
buildLightMap = foldr addInstruction M.empty
 where
  addInstruction :: Instruction -> LightMap -> LightMap
  addInstruction (from, to) instruction =
    instruction
      & M.insertWith S.union from (S.fromList to)
      -- Fold through each destination and add to the map
      & ( \mp ->
            foldr
              ( \a b ->
                  M.insertWith S.union a (S.singleton from) b
              )
              mp
              to
        )

findCorners :: LightMap -> (Integer, Integer, Integer, Integer)
findCorners lm = let [a, b, c, d] = M.keys $ M.filter ((== 2) . length) lm in (a, b, c, d)

findSides :: LightMap -> [Integer]
findSides lm = lm & M.filter ((== 3) . length) & M.keys

findStandard :: LightMap -> [Integer]
findStandard = M.keys . M.filter ((== 4) . length)

shortestPath :: Integer -> Integer -> LightMap -> Maybe Integer
shortestPath from to lm = fst <$> aStar (lm M.!) (\_ _ -> 1) (const 1) (== to) from

findCentre :: LightMap -> Maybe Integer
findCentre lm = do
  let others = findStandard lm
  join $ findM (isCentre lm) others


--This is the centre node if it's the same distance to all four corners
isCentre :: LightMap -> Integer -> Maybe Bool
isCentre lm light = do
  let (c1, c2, c3, c4) = findCorners lm
  distances <- traverse (\c -> shortestPath light c lm) [c1, c2, c3, c4]
  pure $ length (S.fromList distances) == 1
