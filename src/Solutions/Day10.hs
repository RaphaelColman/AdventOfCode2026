{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}

module Solutions.Day10 (
  aoc10,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.Geometry (Grid, Point, enumerateMultilineStringToVectorMap)
import Control.Lens (makeLenses)
import Data.Function ((&))
import qualified Data.Map as M
import Text.Trifecta (CharParsing (anyChar), Parser, TokenParsing (token), oneOf, some)

type Robot = Point
type Shelter = Point
data Structure = Crystal | Path deriving (Eq, Show, Enum, Ord)

data Region = MkRegion
  { _robots :: ![Point]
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
  pure $ enumerateMultilineStringToVectorMap cs
 where
  gridChar = oneOf "#@.S"

initRegion :: Grid Char -> Region
initRegion grd = MkRegion robots shelters mp
 where
  robots = M.filter (== '@') grd & M.keys
  shelters = M.filter (== 'S') grd & M.keys
  mp =
    M.map
      ( \case
          '#' -> Crystal
          _ -> Path
      )
      grd

part1 grids = map initRegion grids
