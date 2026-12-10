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
import Common.Geometry (Grid, Point, enumerateMultilineStringToVectorMap)
import Data.Function ((&))
import Data.List (unfoldr)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Linear.V2 (V2 (V2), _x, _y)
import Linear.Vector
import Text.Trifecta (CharParsing (anyChar), Parser, some)

aoc9 :: IO ()
aoc9 = do
  printTestSolutions 9 $ MkAoCSolution parseInput part1

-- printSolutions 9 $ MkAoCSolution parseInput part2

parseInput :: Parser (Grid Char)
parseInput = enumerateMultilineStringToVectorMap <$> some anyChar

part1 grid = adjacentConnectors nxt $ V2 1 0
  where nxt = stepGrid grid

adjacentConnectors :: Grid Char -> Point -> [Point]
adjacentConnectors grid p =
  filter
    ( \direction -> fromMaybe False $ do
        connectors <- connectors <$> M.lookup (p + direction) grid
        pure $ (-direction) `elem` connectors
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

deriveTraces :: Grid Char -> Grid Char
deriveTraces grid =
  unfoldr
    ( \g ->
        stepGrid g & (\gs -> traceVectorMap gs $ if gs == g then Nothing else Just (g, gs))
    )
    grid
    & last

right :: V2 Int
right = unit _x

left :: V2 Int
left = -unit _x

up :: V2 Int
up = -unit _y

down :: V2 Int
down = unit _y

connectors :: Char -> [Point]
connectors c = case c of
  'F' -> [right, down] -- right and down
  '7' -> [left, down] -- left, down
  'L' -> [right, up]
  'J' -> [left, up]
  '|' -> [up, down]
  '-' -> [left, right]
  '.' -> [up, down, left, right] -- unknown for the moment so can connect anywhere
  '#' -> []
  c -> error $ "unexpected char: " ++ [c]

-- Could use a central map we reverse?
-- There has got to be a better way of doing this!
-- Eh this doesn't work anyway. The second step fails on V2 1 0. The points on either side of it are F and 7, so it should be a - connector
-- otherwise the F and the 7 would be left connected to nothing.
-- But the pt below it is still empty, so it concludes that LEFT, RIGHT and DOWN are all free and can't find a piece to fit.
-- What is this rule? If you have two known surrounding connectors at all then you should connect them? (ignoring . because that's unknown)
--
-- So maybe we start by getting "known" adjacent connectors. For example an 'F' to my left narrows down the possible tiles to 7, J and -
-- then an | below would narrow it down to 1
-- So simply put: if I have two adjacent "known" connectors then I can find the correct tile.
-- Otherwise, put down a tile only if there are only 2 possible connectors
findConnector :: [Point] -> Maybe Char
findConnector cs = case cs of
  [v1, v2] -> findConnector' $ S.fromList [v1, v2]
  _ -> Nothing
 where
  findConnector' xs
    | xs == S.fromList [right, down] = Just 'F'
    | xs == S.fromList [left, down] = Just '7'
    | xs == S.fromList [right, up] = Just 'L'
    | xs == S.fromList [left, up] = Just 'J'
    | xs == S.fromList [up, down] = Just '|'
    | xs == S.fromList [left, right] = Just '-'
    | otherwise = Nothing
