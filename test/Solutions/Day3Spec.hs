module Solutions.Day3Spec (spec) where

import Solutions.Day3 (parseInput, part1, part2)
import Test.Hspec (Spec, describe, it, pending, shouldBe)
import Utils (parseTestFile)

spec :: Spec
spec = do
  describe "Both parts should be correct" $ do
    it "part 1" $ do
      trees <- parseTestFile 3 parseInput
      part1 trees `shouldBe` 5
    it "part 2" $ do
      trees <- parseTestFile 3 parseInput
      part2 trees `shouldBe` 6
