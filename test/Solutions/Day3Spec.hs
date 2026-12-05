module Solutions.Day3Spec (spec) where

import Common.FileUtils (getTestInputFile)
import Common.Geometry (Point)
import Control.Monad.Except (runExceptT)
import Data.Set as S (Set)
import Solutions.Day3 (parseInput, part1, part2)
import Test.Hspec (Spec, describe, it, pending, shouldBe)
import Text.Trifecta (foldResult, parseString)
import Text.Trifecta.Result (Result)
import Web.AoCUtils (getTestPuzzleInput)

spec :: Spec
spec = do
  describe "Both parts should be correct" $ do
    it "part 1" $ do
      trees <- parseTestFile
      part1 trees `shouldBe` 5
    it "part 2" $ do
      trees <- parseTestFile
      part2 trees `shouldBe` 6

parseTestFile :: IO (S.Set Point)
parseTestFile = do
  fileContents <- getTestInputFile "2026" 3
  let result = parseString parseInput mempty fileContents
  pure $ foldResult (\errInfo -> error "Failed to parse") id result
