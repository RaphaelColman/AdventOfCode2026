module Solutions.Day3 (
  aoc3,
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

aoc3 :: IO ()
aoc3 = do
  printSolutions 3 $ MkAoCSolution parseInput part1
  printSolutions 3 $ MkAoCSolution parseInput part2

parseInput :: Parser Trees
parseInput = do
  grid <- enumerateMultilineStringToVectorMap <$> some anyChar
  pure $ M.keysSet $ M.filter (== '#') grid

-- part1 :: Set Point -> Int
part1 trees = flip runReader trees $ do
  t <- ask
  uniqueSquares <-
    t
      & S.toList
      & traverse getValidSquares
      <&> S.unions
  pure $ length uniqueSquares

part2 trees = part1 trees

getValidSquares :: Point -> Reader Trees (S.Set (S.Set Point))
getValidSquares p = do
  trees <- ask
  pure $
    trees
      & SU.mapMaybe (deriveSquare' p)
      & S.filter (all (`S.member` trees))

{- | provided p2 has the same x and a larger y compared to p1, returns the set of points
 deriving a square from these points. Otherwise returns Nothing
-}
-- deriveSquare :: Point -> Point -> Maybe (S.Set Point)
-- deriveSquare p@(V2 px py) o@(V2 ox oy) = do
--   guard $ (px == ox) && (oy > py)
--   let length = oy - py
--   pure $
--     S.fromList
--       [ p
--       , o
--       , V2 (px + length) py
--       , V2 (px + length) (py + length)
--       ]

deriveSquare' :: Point -> Point -> Maybe (S.Set Point)
deriveSquare' p@(V2 px py) o@(V2 ox oy)
  | p == o = Nothing
  | otherwise = Just $ S.fromList [p, o, p + prp, o + prp]
 where
  diff = o - p
  prp = perp diff

{-
 - For a single point: look along the x axis and along the y axis for other points. This gets you your potential square sizes. Then
 - check for the existance of a square for each size.
 -
 - Do we only need to check right and down (so +x and +y)? I think so. If I have some point where there is another one to the est, then
 - checking that other point will still yield the square. Checking only east and south should prevent us finding duplicates
 -}
