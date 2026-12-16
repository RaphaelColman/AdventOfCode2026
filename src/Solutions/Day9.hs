{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NegativeLiterals #-}

module Solutions.Day9 (
  aoc9,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.Debugging (traceVectorMap)
import Common.Geometry (Grid, Point, down, enumerateMultilineStringToVectorMap, left, right, up)
import Data.Function ((&))
import Data.List (partition, unfoldr)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Monoid (Sum (..))
import qualified Data.Set as S
import Debug.Trace (traceShow)
import Linear (V2 (V2))
import Text.Trifecta (CharParsing (anyChar), Parser, some)

data Connector = Fixed Point | Unfixed Point deriving (Eq, Show, Ord)

aoc9 :: IO ()
aoc9 = do
  printSolutions 9 $ MkAoCSolution parseInput part1

-- printSolutions 9 $ MkAoCSolution parseInput part2

parseInput :: Parser (Grid Char)
parseInput = enumerateMultilineStringToVectorMap <$> some anyChar

part1 grid = gridCost result
 where
  result = runGrid grid

adjacentConnectors :: Grid Char -> Point -> [Connector]
adjacentConnectors grid p =
  concat $
    mapMaybe
      ( \direction -> do
          connectors <- connectors <$> M.lookup (p + direction) grid
          pure $
            mapMaybe
              ( \case
                  Fixed p -> if (-direction) == p then Just (Fixed direction) else Nothing
                  Unfixed p -> if (-direction) == p then Just (Unfixed direction) else Nothing
              )
              connectors
      )
      [up, right, down, left]

stepGrid :: Grid Char -> Grid Char
stepGrid grid =
  M.mapWithKey
    ( \pt v -> case v of
        '.' -> fromMaybe v $ findConnector $ adjacentConnectors grid pt
        _ -> v
    )
    grid

runGrid :: Grid Char -> Grid Char
runGrid grid =
  unfoldr
    ( \grid' ->
        let next = stepGrid grid'
         in if next /= grid'
              then Just (next, next)
              else Nothing
    )
    grid
    & last -- should be lastMay. Deal with later

deriveTraces :: Grid Char -> Grid Char
deriveTraces grid =
  unfoldr
    ( \g ->
        stepGrid g & (\gs -> traceVectorMap gs $ if gs == g then Nothing else Just (g, gs))
    )
    grid
    & last

connectors :: Char -> [Connector]
connectors c = case c of
  'F' -> map Fixed [right, down] -- right and down
  '7' -> map Fixed [left, down] -- left, down
  'L' -> map Fixed [right, up]
  'J' -> map Fixed [left, up]
  '|' -> map Fixed [up, down]
  '-' -> map Fixed [left, right]
  '.' -> map Unfixed [up, down, left, right] -- unknown for the moment so can connect anywhere
  '#' -> []
  c -> error $ "unexpected char: " ++ [c]

-- If 2 total then good
-- If 2 fixed good
findConnector :: [Connector] -> Maybe Char
findConnector cs
  | length cs == 2 = map getDirection cs & S.fromList & findConnector'
  | length fixed == 2 = map getDirection fixed & S.fromList & findConnector'
  | otherwise = Nothing
 where
  (fixed, unfixed) = partition isFixed cs
  findConnector' xs
    | xs == S.fromList [right, down] = Just 'F'
    | xs == S.fromList [left, down] = Just '7'
    | xs == S.fromList [right, up] = Just 'L'
    | xs == S.fromList [left, up] = Just 'J'
    | xs == S.fromList [up, down] = Just '|'
    | xs == S.fromList [left, right] = Just '-'
    | otherwise = Nothing

-- This all feels wrong
-- Do I want to write a functor?
isFixed :: Connector -> Bool
isFixed (Fixed _) = True
isFixed (Unfixed _) = False

getDirection :: Connector -> Point
getDirection (Fixed p) = p
getDirection (Unfixed p) = p

baseTraceCost :: Char -> Integer
baseTraceCost c = case c of
  '|' -> 2
  '-' -> 3
  'F' -> 5
  '7' -> 7
  'L' -> 11
  'J' -> 13
  '.' -> 0
  '#' -> 0
  c -> error $ "unexpected char: " ++ [c]

gridCost :: Grid Char -> Integer
gridCost grid =
  M.foldMapWithKey
    ( \(V2 x y) c ->
        let positionFactor = toInteger (1 + y + (1000 * x))
         in Sum $ baseTraceCost c * positionFactor
    )
    grid
    & getSum

foo = Sum (5 :: Integer)
