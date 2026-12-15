{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TemplateHaskell #-}

module Solutions.Day10 (
  aoc10,
) where

import Algorithm.Search (aStar, dijkstra)
import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.Debugging (traceVectorMap)
import Common.Geometry (Grid, Point, enumerateMultilineStringToVectorMap, gridNeighbours)
import Control.Lens (makeLenses)
import Control.Lens.Getter ((^.))
import Control.Lens.Setter ((.~))
import Control.Monad (guard, when)
import Data.Function ((&))
import qualified Data.Map as M
import Debug.Trace (traceShow, traceShowM)
import Linear.V2
import Text.Trifecta (CharParsing (anyChar), Parser, TokenParsing (token), oneOf, some)

type Robot = Point
type Shelter = Point
data Structure = CRYSTAL | PATH deriving (Eq, Show, Enum, Ord)

data Region = MkRegion
  { _movingRobot :: !Point
  -- ^ The moving robot should not also be in the list of robots (maybe this should be a queue)
  , _robots :: ![Point]
  , _shelters :: ![Point]
  , _mp :: !(Grid Structure)
  }
  deriving (Eq, Show, Ord)

makeLenses ''Region

aoc10 :: IO ()
aoc10 = do
  printTestSolutions 10 $ MkAoCSolution parseInput part1

-- printSolutions 10 $ MkAoCSolution parseInput part2

parseInput :: Parser [Grid Char]
parseInput = some $ token parseRegion

parseRegion :: Parser (Grid Char)
parseRegion = do
  cs <- token $ some gridChar
  traceShowM cs
  pure $ enumerateMultilineStringToVectorMap cs
 where
  gridChar = oneOf "#@.S\n"

initRegion :: Grid Char -> Region
initRegion grd = MkRegion firstRobot rest shelters mp
 where
  firstRobot : rest = M.filter (== '@') grd & M.keys
  shelters = M.filter (== 'S') grd & M.keys
  mp =
    M.map
      ( \case
          '#' -> CRYSTAL
          _ -> PATH
      )
      grd

part1 grids = regions
 where
  regions = map initRegion grids

nextPoints :: Region -> [Point]
nextPoints region = do
  neighbour <-
    gridNeighbours region._mp region._movingRobot
      & M.filter (== PATH)
      & M.keys
  guard $ neighbour `notElem` region._robots -- If we ever have to move the robots simultaneously then this won't work.
  pure neighbour

nextStates :: Region -> [Region]
nextStates region = map (\p -> region & movingRobot .~ p) $ nextPoints region

finished :: Region -> Bool
finished region = region._movingRobot `elem` region._shelters

findShortestPath :: Region -> Maybe (Integer, [Region])
findShortestPath = dijkstra nextStates (\_ _ -> 1) finished
