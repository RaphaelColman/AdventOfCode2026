{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NegativeLiterals #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TemplateHaskell #-}

module Solutions.Day9 (
  aoc9,
  possibleTraces,
  parseInput,
  part1,
  part2,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.Debugging (traceLns, traceLnsM, traceShowIf, traceVectorMap)
import Common.Geometry (Grid, Point, down, enumerateMultilineStringToVectorMap, gridNeighbours, gridOrthogonalNeighbours, left, renderVectorMap, right, up)
import Control.Lens (makeLenses)
import Control.Lens.Getter ((^.))
import Control.Lens.Setter ((%~), (.~))
import Control.Monad (guard)
import Data.Foldable (find)
import Data.Function ((&))
import Data.List (partition, singleton, unfoldr)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum (..))
import qualified Data.Set as S
import Debug.Trace (traceShow, traceShowM)
import Linear (Trace (trace), V2 (V2))
import Text.Trifecta (CharParsing (anyChar), Parser, some)

data BoardState = MkBoardState
  { _grid :: !(Grid Char)
  , _position :: !Point
  , _facing :: !Point -- The direction we've just come in
  , _steps :: !Integer
  , _expectedNumberOfSteps :: !Integer
  }

makeLenses ''BoardState

aoc9 :: IO ()
aoc9 = do
  -- printTestSolutions 9 $ MkAoCSolution parseInput part1

  printTestSolutions 9 $ MkAoCSolution parseInput part2

parseInput :: Parser (Grid Char)
parseInput = enumerateMultilineStringToVectorMap <$> some anyChar

part1 = gridCost . runGrid

-- For my test input, the expected number of steps is 19046
part2 grid' = gridCost $ (^. grid) $ runBoard filledIn
 where
  filledIn = runGrid grid' -- Fill in everything we can using the logic from part 1

-- Could try a DFS instead? Not sure that would be better
runBoard :: Grid Char -> BoardState
runBoard grid = go [initialState]
 where
  initialState = MkBoardState grid (V2 1 0) right 0 expectedNoOfSteps -- The top left-hand corner will always be 'F', so its safe to start on the one next to it facing right
  expectedNoOfSteps = toInteger $ length $ M.filter (/= '#') grid
  go :: [BoardState] -> BoardState
  go [] = error "No valid states remain"
  go states = case finished of
    Just fin -> fin
    Nothing -> go $ concatMap stepBoardState states
   where
    finished = find isTerminated states

stepBoardState :: BoardState -> [BoardState]
stepBoardState state = do
  let currentTrace = M.findWithDefault '#' state._position state._grid
  guard (currentTrace /= '#')
  guard $ not (isTerminatedEarly state)
  guard $ validDirection currentTrace state._facing
  guard $ state._steps < state._expectedNumberOfSteps -- We should never reach here actually because of isTerminatedEarly
  -- We need another guard to check we haven't trespassed onto a trace facing the wrong direction (eg travelled left into '|')
  case currentTrace of
    '.' -> placeTile
    _ -> pure $ travel currentTrace
 where
  -- Things to try: check neighbouring tiles with '.'. If one of those has only one available path, then it must be the one we connect to
  -- And (might be the same thing): calling runBoard between each placement is too expensive. But we could just call runBoard for any neighbouring
  -- tiles with '.' in them.
  placeTile :: [BoardState]
  placeTile = do
    trc <- S.toList $ possibleTracesFromPoint state._grid state._position
    let newState = state & grid %~ M.insert state._position trc
    maybe [] singleton $ runGridForSurroundingArea newState
  -- pure newState
  travel :: Char -> BoardState
  travel c =
    state
      & position %~ (+ moveDirection)
      & facing .~ moveDirection
      & steps %~ (+ 1)
   where
    -- All of these will be fixed because we're only in here for real traces, not '.' or '#'
    moveDirection = traceMap M.! c & S.filter (/= -state._facing) & S.toList & head
  validDirection :: Char -> Point -> Bool
  validDirection currentTrace facing
    | currentTrace == '.' = True
    | otherwise = (-facing) `S.member` (traceMap M.! currentTrace)

{- | If we have just placed a new trace, we should check if neighbouring tiles
can be derived. We might also hit an invalid state (eg 3 traces connecting to a . or
a . with > 3 obstructions). In that case we return a nothing.
-}
runGridForSurroundingArea :: BoardState -> Maybe BoardState
runGridForSurroundingArea state = do
  newGrid <- go [state._position] state._grid
  pure $ state & grid .~ newGrid
 where
  go :: [Point] -> M.Map Point Char -> Maybe (M.Map Point Char)
  go tiles grid' = do
    let unplacedNeighbours = concatMap (M.keys . M.filter (== '.') . gridOrthogonalNeighbours grid') tiles
    updated <- M.fromList . filter ((/= '.') . snd) <$> traverse updateTile unplacedNeighbours
    let newGrid = updated `M.union` grid'
    case length updated of
      0 -> Just newGrid
      _ -> go (M.keys updated) newGrid -- go with updated is wrong. We need to call go with neighbours of updated
  updateTile :: Point -> Maybe (Point, Char)
  updateTile pt
    | null possibleTraces = Nothing
    | length possibleTraces == 1 = Just (pt, S.findMax possibleTraces)
    | otherwise = Just (pt, '.')
   where
    possibleTraces = possibleTracesFromPoint state._grid pt

{-
 - We have to have visited every non-obstructed tile in order to have
 - a complete circuit
-}
isTerminated :: BoardState -> Bool
isTerminated state = state._steps == state._expectedNumberOfSteps - 1 -- We started in V2 1 0 so we've skipped 1 step

{- | It might be possible to "short circuit" and make it back to the
 - top-left hand corner without having completed the board. In that case this
 - is an invalid attempt.
-}
isTerminatedEarly :: BoardState -> Bool
isTerminatedEarly state = state._position == V2 0 0 && not (isTerminated state)

-- Returns a tuple of connectors and obstructions
adjacentConnectors :: Grid Char -> Point -> ([Point], [Point])
adjacentConnectors grid p =
  foldr
    ( \direction (cs, obs) ->
        let tile = M.findWithDefault '#' (p + direction) grid
            result
              | tile == '#' = (cs, direction : obs)
              | tile == '.' = (cs, obs)
              | otherwise =
                  if (-direction) `S.member` (traceMap M.! tile)
                    then (direction : cs, obs)
                    else (cs, direction : obs)
         in result
    )
    ([], [])
    [up, down, right, left]

stepGrid :: Grid Char -> Grid Char
stepGrid grid =
  M.mapWithKey
    ( \pt v -> case v of
        '.' ->
          let traces = uncurry possibleTraces $ adjacentConnectors grid pt
           in if length traces == 1
                then S.findMax traces
                else '.'
        _ -> v
    )
    grid

runGrid :: Grid Char -> Grid Char
runGrid grid =
  grid
    : unfoldr
      ( \grid' ->
          let next = stepGrid grid'
           in if next == grid'
                then Nothing
                else Just (next, next)
      )
      grid
    & last

possibleTracesFromPoint :: Grid Char -> Point -> S.Set Char
possibleTracesFromPoint grid = uncurry possibleTraces . adjacentConnectors grid

possibleTraces :: [Point] -> [Point] -> S.Set Char
possibleTraces connectors obstructions
  | length validForConnectors == 1 = M.keysSet validForConnectors
  | otherwise = M.keysSet remaining
 where
  validForConnectors = foldr (\direction mp -> M.filter (\ds -> direction `S.member` ds) mp) traceMap connectors
  remaining = foldr (\direction mp -> M.filter (\ds -> direction `S.notMember` ds) mp) validForConnectors obstructions

traceMap :: M.Map Char (S.Set Point)
traceMap =
  M.fromList
    [ ('F', S.fromList [right, down])
    , ('7', S.fromList [left, down])
    , ('L', S.fromList [right, up])
    , ('J', S.fromList [left, up])
    , ('|', S.fromList [up, down])
    , ('-', S.fromList [left, right])
    ]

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

instance Show BoardState where
  show :: BoardState -> String
  show state = "steps: " ++ show state._steps ++ " currentTile: " ++ [currentTile] ++ renderVectorMap newGrid
   where
    positionCharacter
      | state._facing == right = '>'
      | state._facing == left = '<'
      | state._facing == up = '^'
      | state._facing == down = 'v'
      | otherwise = '?' -- we shouldn't get to here
    newGrid = M.insert state._position positionCharacter state._grid
    currentTile = state._grid M.! state._position
