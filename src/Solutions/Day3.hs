module Solutions.Day3 (
  aoc3,
  parseInput,
  part1,
  part2,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.Debugging (traceVectorSet)
import Common.Geometry (Grid, Point, enumerateMultilineStringToVectorMap)
import Common.SetUtils as SU (mapMaybe)
import Control.Lens ((^.))
import Control.Monad (guard)
import Control.Monad.Reader (
  MonadReader (ask),
  Reader,
  guard,
  runReader,
 )
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map as M (filter, keysSet)
import Data.Set as S (Set, filter, fromList, member, toList)
import qualified Data.Set as S
import Debug.Trace (traceM, traceShow, traceShowM)
import Linear.V2 (V2 (V2), perp, _x, _y)
import Text.Trifecta (Parser, anyChar, some)

type Trees = S.Set Point
data State = MkState
  { _trees :: !Trees
  , _includeDiagonals :: !Bool
  }
  deriving (Eq, Ord, Show)

aoc3 :: IO ()
aoc3 = do
  printSolutions 3 $ MkAoCSolution parseInput part1
  printSolutions 3 $ MkAoCSolution parseInput part2

parseInput :: Parser Trees
parseInput = do
  grid <- enumerateMultilineStringToVectorMap <$> some anyChar
  pure $ M.keysSet $ M.filter (== '#') grid

part1 :: Trees -> Int
part1 = solve False

part2 :: Trees -> Int
part2 = solve True

solve :: Bool -> Trees -> Int
solve includeDiagonal trees = flip runReader (MkState trees includeDiagonal) $ do
  (MkState t _) <- ask
  uniqueSquares <-
    t
      & S.toList
      & traverse getValidSquares
      <&> S.unions
  pure $ length uniqueSquares

getValidSquares :: Point -> Reader State (S.Set (S.Set Point))
getValidSquares p = do
  (MkState trees includeDiagonal) <- ask
  pure $
    trees
      & SU.mapMaybe (deriveSquare includeDiagonal p)
      & S.filter (all (`S.member` trees))

deriveSquare :: Bool -> Point -> Point -> Maybe (S.Set Point)
deriveSquare includeDiagonal p@(V2 px py) o@(V2 ox oy)
  | p == o = Nothing
  | otherwise = do
      guard (includeDiagonal || px == ox)
      pure $ S.fromList [p, o, p + prp, o + prp]
 where
  diff = o - p
  prp = perp diff
