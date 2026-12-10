{-# LANGUAGE LambdaCase #-}

module Solutions.Day7 (
  aoc7,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.Geometry (Point)
import qualified Common.SetUtils as SU
import Data.Foldable (find)
import Data.Function ((&))
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Debug.Trace (traceShow, traceShowM)
import GHC.Base (divInt)
import GHC.IO.Encoding.Iconv (mkIconvEncoding)
import Linear.V2 (V2 (V2))
import Safe (headMay)
import Text.Parser.Combinators (choice, some)
import Text.Trifecta (CharParsing (string), Parser, Parsing (try), TokenParsing (token), alphaNum, commaSep, integer, upper)

aoc7 :: IO ()
aoc7 = do
  -- printSolutions 7 $ MkAoCSolution parseInput part1

  printSolutions 7 $ MkAoCSolution parseInput part2

data Clue
  = AtClue Point
  | FromClue Point String
  | BetweenClue String String -- A is between B and C
  | EnclosesClue String String -- B encluses A with C (the reverse of the clue above)
  deriving (Eq, Show, Ord)

data ClueLine = ClueLine String Clue deriving (Eq, Show, Ord)

type ClueMap = M.Map String (S.Set Clue)

parseInput :: Parser [ClueLine]
parseInput = some parseClueLine
 where
  parseClueLine = choice $ map (token . try) [parseAtClue, parseFromClue, parseBetweenClue] -- Could probably reduce some duplication in these parsers by moving the try down

parseAtClue :: Parser ClueLine
parseAtClue = do
  ref <- some upper
  string " is at "
  [x, y] <- commaSep integer
  pure $ ClueLine ref $ AtClue (V2 (fromInteger x) (fromInteger y))

parseFromClue :: Parser ClueLine
parseFromClue = do
  ref <- some upper
  string " is "
  [x, y] <- commaSep integer -- integer deals with + and -
  string "from "
  frm <- some upper
  pure $ ClueLine ref $ FromClue (V2 (fromInteger x) (fromInteger y)) frm

parseBetweenClue :: Parser ClueLine
parseBetweenClue = do
  ref <- some upper
  string " is between "
  a <- some upper
  string " and "
  b <- some upper
  pure $ ClueLine ref $ BetweenClue a b

part1 = M.lookup "SHOVEL" . buildLocationMap

part2 cls = resolveKey clueMap "X" []
 where
  clueMap = buildClueMap cls

buildLocationMap :: [ClueLine] -> M.Map String Point
buildLocationMap cls = memo
 where
  memo =
    M.fromList $
      map
        ( \cl@(ClueLine ref clue) -> case clue of
            AtClue p -> (ref, p)
            FromClue v from -> (ref, (memo M.! from) + v)
            BetweenClue a b ->
              let p1 = memo M.! a
                  p2 = memo M.! b
               in (ref, between p1 p2)
            EnclosesClue a b ->
              let p1 = memo M.! a
                  p2 = memo M.! b
               in (ref, encloses p1 p2)
        )
        cls

resolveKey :: ClueMap -> String -> [String] -> Maybe Point
resolveKey cluemap key visited
  | key `elem` visited = traceShow (key, visited, "backtrack") Nothing
  | otherwise =
      SU.mapMaybe
        ( \case
            AtClue p -> traceShow (key, visited, "At", p) $ Just p
            FromClue v from -> do
              r <- resolveKey cluemap from newVisited
              traceShowM (key, visited, "from", from)
              pure (v + r)
            BetweenClue a b -> do
              a' <- resolveKey cluemap a newVisited
              b' <- resolveKey cluemap b newVisited
              traceShowM (key, visited, "between", a, b)
              pure $ between a' b'
            EnclosesClue a b -> do
              a' <- resolveKey cluemap a newVisited
              b' <- resolveKey cluemap b newVisited
              traceShowM (key, visited, "encloses", a, b)
              pure $ encloses a' b'
        )
        clueSet
        & S.toList
        & headMay
 where
  clueSet = cluemap M.! key
  newVisited = visited ++ [key]

buildClueMap :: [ClueLine] -> M.Map String (S.Set Clue)
buildClueMap cls =
  cls
    & map toMapEntry
    & M.fromList
    & M.unionWith S.union extraClues
 where
  toMapEntry (ClueLine ref clue) = (ref, S.singleton clue)
  extraClues =
    concatMap expandClue cls
      & map toMapEntry
      & M.fromList

expandClues :: [ClueLine] -> [ClueLine]
expandClues cls =
  cls ++ extraClues -- Put the extra clues at the end
    & map toMapEntry
    & M.fromListWith (\a b -> b) -- Keep original value in case of conflict
    & M.toList
    & map (uncurry ClueLine)
 where
  toMapEntry (ClueLine ref clue) = (ref, clue)
  extraClues = concatMap expandClue cls

expandClue :: ClueLine -> [ClueLine]
expandClue cl = case cl of
  ClueLine ref (FromClue pt str) -> [ClueLine str (FromClue (-pt) ref)]
  ClueLine ref (BetweenClue a b) -> [ClueLine a (EnclosesClue ref b), ClueLine b (EnclosesClue ref a)]
  _ -> [cl]

between :: Point -> Point -> Point
between p1 p2 = (+ p1) $ (`divInt` 2) <$> (p2 - p1)

-- A is between B and C. So C encloses B with A
-- (A-B) + B
encloses :: Point -> Point -> Point
encloses p1 p2 = (p1 - p2) + p2
