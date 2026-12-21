{-# LANGUAGE QuasiQuotes #-}

module Solutions.Day9Spec (spec) where

import Common.Geometry (down, enumerateMultilineStringToVectorMap, left, right, up)
import qualified Data.Map as M
import qualified Data.Set as S
import Solutions.Day9
import Test.Hspec (Spec, describe, it, pending, shouldBe)
import Text.RawString.QQ
import Utils (parseTestFile)
import Linear.V2
import qualified Data.Set as S

spec :: Spec
spec = do
  describe "Choosing traces from connectors" $ do
    it "Should choose all traces all unfixed" $ do
      possibleTraces [] [] `shouldBe` S.fromList "|-FLJ7"
    it "Should choose 1 trace if there are two connectors" $ do
      possibleTraces [up, down] [] `shouldBe` S.fromList "|"
      possibleTraces [left, down] [] `shouldBe` S.fromList "7"
      possibleTraces [right, down] [] `shouldBe` S.fromList "F"
      possibleTraces [left, right] [up, down] `shouldBe` S.fromList "-"
    it "Should choose 1 trace if there are two obstructions" $ do
      possibleTraces [] [up, down] `shouldBe` S.fromList "-"
      possibleTraces [] [left, down] `shouldBe` S.fromList "L"
      possibleTraces [] [right, down] `shouldBe` S.fromList "J"
    it "Should choose no traces if there > 2 obstructions" $ do
      possibleTraces [] [up, down, left, right] `shouldBe` S.fromList []
      possibleTraces [] [up, down, left] `shouldBe` S.fromList []
    it "Should choose no traces if there are > 2 connectors" $ do
      possibleTraces [up, down, left] [] `shouldBe` S.empty
    it "Should choose all three traces if there is 1 fixed connector and no obstructions" $ do
      possibleTraces [left] [] `shouldBe` S.fromList "-J7"
    it "Should choose two traces if there is 1 connector and 1 obstruction" $ do
      possibleTraces [left] [up] `shouldBe` S.fromList "-7"

  describe "puzzle parts" $ do
    it "Should solve part 1 correctly" $ do
      grid <- parseTestFile 9 parseInput
      part1 grid `shouldBe` 1853455
    it "Should solve part 2 correctly" $ do
      grid <- parseTestFile 9 parseInput
      part2 grid `shouldBe` Just 2663193

  describe "detecting loops" $ do
    it "should detect a basic loop" $ do
      pending
      -- let grid = enumerateMultilineStringToVectorMap easyLoop
      -- closedLoop grid (V2 0 0) 'F' `shouldBe` Just 9

easyLoop :: String
easyLoop = drop 1 $
  [r|
F--7
|..|
L--J
|]
