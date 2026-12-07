module Solutions.Day6 (
  aoc6,
) where

import Algorithm.Search ( aStar )
import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.Geometry (Grid, Point)
import Control.Monad (guard, join)
import Control.Monad.Extra (findM)
import Data.Function ((&))
import Data.List (find)
import qualified Data.Map as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Debug.Trace (traceShow)
import Linear (V2 (..))
import Text.Trifecta (Parser, char, commaSep, integer, some)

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

part1 instructions = translated M.! 2026
 where
  lm = buildLightMap instructions
  grid = placeAllNodes lm & convertToGrid
  allGrids = generateAllGrids lm
  translated = head $ mapMaybe (translateToCorrectOrientation actualKnownLights) allGrids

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

-- This is the centre node if it's the same distance to all four corners
isCentre :: LightMap -> Integer -> Maybe Bool
isCentre lm light = do
  let (c1, c2, c3, c4) = findCorners lm
  distances <- traverse (\c -> shortestPath light c lm) [c1, c2, c3, c4]
  pure $ length (S.fromList distances) == 1

nodeType :: LightMap -> Integer -> LightType
nodeType lm i
  | numChildren == 2 = CORNER
  | numChildren == 3 = EDGE
  | numChildren == 4 = CENTRE
  | otherwise = error "Unexpected number of children. Should be 2-4"
 where
  numChildren = length $ lm M.! i

generateAllTopRows :: LightMap -> [[Integer]]
generateAllTopRows lm = map (completeTopRow lm) seeds
 where
  seeds =
    M.filter ((== 2) . length) lm
      & M.toList
      & concatMap (\(corner, neighbours) -> let [n1, n2] = S.toList neighbours in [[n1, corner], [n2, corner]])

placeTopRow :: LightMap -> [Integer]
placeTopRow lm = completeTopRow lm [firstNeighbour, c1]
 where
  (c1, c2, c3, c4) = findCorners lm
  firstNeighbour = S.findMin $ lm M.! c1 -- Should use an IntSet for this.

completeTopRow :: LightMap -> [Integer] -> [Integer]
completeTopRow lm placed@(h : rest)
  | nodeType lm h == CORNER = placed
  | otherwise = completeTopRow lm (next : placed)
 where
  candidates = (`S.difference` S.fromList placed) $ lm M.! h
  next =
    lm M.! h
      & (`S.difference` S.fromList placed)
      & S.filter ((/= CENTRE) . nodeType lm)
      & S.findMin

-- This needs to know about all of the nodes which have been placed already
-- so it should be placeNextRow :: LightMap -> [[Integer]] -> Maybe [Integer] ?
placeNextRow :: LightMap -> [[Integer]] -> Maybe [Integer]
placeNextRow lm allRows@(previousRow : rest) = traverse (findOnlyNode lm) previousRow
 where
  findOnlyNode :: LightMap -> Integer -> Maybe Integer
  findOnlyNode lm i =
    lm M.! i
      & (`S.difference` rowAsSet)
      & S.lookupMin
  rowAsSet = S.fromList $ concat allRows

placeAllNodes :: LightMap -> [[Integer]]
placeAllNodes lm = go [topRow]
 where
  topRow = placeTopRow lm
  -- Would unfold work here?
  go :: [[Integer]] -> [[Integer]]
  go rows =
    let next = placeNextRow lm rows
     in case next of
          Just nextRow -> go (nextRow : rows)
          Nothing -> rows

deriveGrid :: LightMap -> [Integer] -> [[Integer]]
deriveGrid lm topRow = go [topRow]
 where
  go :: [[Integer]] -> [[Integer]]
  go rows =
    let next = placeNextRow lm rows
     in case next of
          Just nextRow -> go (nextRow : rows)
          Nothing -> rows

generateAllGrids :: M.Map Integer (S.Set Integer) -> [M.Map Integer (V2 Int)]
generateAllGrids lm = map (convertToGrid . deriveGrid lm) topRows
 where
  topRows = generateAllTopRows lm

convertToGrid :: [[Integer]] -> M.Map Integer (V2 Int)
convertToGrid xxs =
  zipWith (\x row -> zipWith (\y val -> (val, V2 x y)) [0 ..] row) [0 ..] xxs
    & concat
    & M.fromList

isCorrectOrientiation :: KnownLights -> M.Map Integer (V2 Int) -> Bool
isCorrectOrientiation (one, two, three) grid = translated M.! 2 == two && translated M.! 3 == three
 where
  differenceVector = one - (grid M.! 1)
  translated = M.map (+ differenceVector) grid

translateToCorrectOrientation :: KnownLights -> M.Map Integer (V2 Int) -> Maybe (M.Map Integer (V2 Int))
translateToCorrectOrientation (one, two, three) grid
  | translated M.! 2 == two && translated M.! 3 == three = Just translated
  | otherwise = Nothing
 where
  differenceVector = one - (grid M.! 1)
  translated = M.map (+ differenceVector) grid

type KnownLights = (V2 Int, V2 Int, V2 Int)

testKnownLights = (V2 11 20, V2 10 22, V2 12 20)
actualKnownLights = (V2 47 30, V2 29 59, V2 56 35)
