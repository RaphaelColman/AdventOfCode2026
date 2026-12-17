{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NegativeLiterals #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TemplateHaskell #-}

module Solutions.Day9 (
  aoc9,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.Debugging (traceLns, traceShowIf, traceVectorMap)
import Common.Geometry (Grid, Point, down, enumerateMultilineStringToVectorMap, left, renderVectorMap, right, up)
import Control.Lens (makeLenses)
import Control.Lens.Getter ((^.))
import Control.Lens.Setter ((%~), (.~))
import Control.Monad (guard)
import Data.Foldable (find)
import Data.Function ((&))
import Data.List (partition, unfoldr)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Monoid (Sum (..))
import qualified Data.Set as S
import Debug.Trace (traceShow, traceShowM)
import Linear (V2 (V2))
import Text.Trifecta (CharParsing (anyChar), Parser, some)

data Connector = Fixed Point | Unfixed Point deriving (Eq, Show, Ord)

data BoardState = MkBoardState
  { _grid :: !(Grid Char)
  , _position :: !Point
  , _facing :: !Point -- The direction we've just come in
  , _steps :: !Integer
  }
  deriving (Eq, Ord)

makeLenses ''BoardState

aoc9 :: IO ()
aoc9 = do
  -- printSolutions 9 $ MkAoCSolution parseInput part1
  printTestSolutions 9 $ MkAoCSolution parseInput part2

parseInput :: Parser (Grid Char)
parseInput = enumerateMultilineStringToVectorMap <$> some anyChar

part1 = gridCost . runGrid

part2 grid' = gridCost $ (^. grid) $ runBoard filledIn
 where
  filledIn = runGrid grid' -- Fill in everything we can using the logic from part 1

runBoard :: Grid Char -> BoardState
runBoard grid = go [initialState]
 where
  initialState = MkBoardState grid (V2 1 0) right 0 -- The top left-hand corner will always be 'F', so its safe to start on the one next to it facing right
  go :: [BoardState] -> BoardState
  go [] = error "No valid states remain"
  go states = case finished of
    Just fin -> fin
    Nothing -> go $ concatMap stepBoardState states
   where
    finished = find isTerminated states

stepBoardState :: BoardState -> [BoardState]
stepBoardState state = do
  -- let currentTrace = traceShowIf (state._position == V2 0 0) state $ M.findWithDefault '#' state._position state._grid
  let currentTrace = M.findWithDefault '#' state._position state._grid
  guard (currentTrace /= '#')
  guard $ not (isTerminatedEarly state)
  guard $ validDirection currentTrace state._facing
  -- We need another guard to check we haven't trespassed onto a trace facing the wrong direction (eg travelled left into '|')
  -- guard (state._steps < 10) -- for debugging
  case currentTrace of
    '.' -> placeTile
    _ -> pure $ travel currentTrace
 where
  placeTile :: [BoardState]
  placeTile = do
    trc <- possibleTraces state._facing
    pure $ state & grid %~ M.insert state._position trc
  travel :: Char -> BoardState
  travel c =
    state
      & position %~ (+ moveDirection)
      & facing .~ moveDirection
      & steps %~ (+ 1)
   where
    -- All of these will be fixed because we're only in here for real traces, not '.' or '#'
    moveDirection = connectors c & map getDirection & filter (/= -state._facing) & head
  validDirection :: Char -> Point -> Bool
  validDirection currentTrace facing = -facing `elem` map getDirection (connectors currentTrace)

{-
 - We have to have visited every non-obstructed tile in order to have
 - a complete circuit
-}
isTerminated :: BoardState -> Bool
isTerminated state = state._steps == nonObstructedTiles - 1
 where
  nonObstructedTiles = toInteger $ length $ M.filter (/= '#') state._grid

{- | It might be possible to "short circuit" and make it back to the
 - top-left hand corner without having completed the board. In that case this
 - is an invalid attempt.
-}
isTerminatedEarly :: BoardState -> Bool
isTerminatedEarly state = state._position == V2 0 0 && not (isTerminated state)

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
        '.' -> fromMaybe v $ findTrace $ adjacentConnectors grid pt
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
findTrace :: [Connector] -> Maybe Char
findTrace cs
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

possibleTraces :: Point -> [Char]
possibleTraces facingDirection
  | facingDirection == up = "|F7"
  | facingDirection == down = "|LJ"
  | facingDirection == right = "-7J"
  | facingDirection == left = "-FL"
  | otherwise = error $ "unexpected direction: " ++ show facingDirection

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
