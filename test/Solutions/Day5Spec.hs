module Solutions.Day5Spec (spec) where

import Solutions.Day5 (
  Button (Append, Bksp, Divide, Multiply, Oct, Replace),
  part1,
  part2,
 )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "Both parts should be correct" $ do
    it "part 1" $ do
      part1 testButtons `shouldBe` 4268
    it "part 2" $ do
      part2 testButtons `shouldBe` 35332647

testButtons :: [Button]
testButtons = [Append '9', Multiply 9, Divide 2, Replace '1' '9', Oct, Bksp]
