module Solutions.Day7 (
  aoc7,
) where

import Common.AoCSolutions (
  AoCSolution (MkAoCSolution),
  printSolutions,
  printTestSolutions,
 )
import Common.Geometry (Point)
import qualified Data.Map as M
import Debug.Trace (traceShowM)
import GHC.Base (divInt)
import GHC.IO.Encoding.Iconv (mkIconvEncoding)
import Linear.V2 (V2 (V2))
import Text.Parser.Combinators (choice, some)
import Text.Trifecta (CharParsing (string), Parser, Parsing (try), TokenParsing (token), alphaNum, commaSep, integer, upper)

aoc7 :: IO ()
aoc7 = do
  printSolutions 7 $ MkAoCSolution parseInput part1

-- printSolutions 7 $ MkAoCSolution parseInput part2

data Clue = AtClue Point | FromClue Point String | BetweenClue String String deriving (Eq, Show, Ord)
data ClueLine = ClueLine String Clue deriving (Eq, Show, Ord)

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

part1 = M.lookup "SHOVEL" .  buildLocationMap 

buildLocationMap :: [ClueLine] -> M.Map String Point
buildLocationMap cls = memo
 where
  memo =
    M.fromList $
      map
        ( \(ClueLine ref clue) -> case clue of
            AtClue p -> (ref, p)
            FromClue v from -> (ref, (memo M.! from) + v)
            BetweenClue a b ->
              let p1 = memo M.! a
                  p2 = memo M.! b
               in (ref, between p1 p2)
        )
        cls

between :: Point -> Point -> Point
between p1 p2 = (+ p1) $ (`divInt` 2) <$> (p2 - p1)
