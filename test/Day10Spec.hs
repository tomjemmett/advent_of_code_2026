module Day10Spec (spec) where

import SpecHelper

spec :: Spec
spec = describe "Day 10" $ do
  (sample, actual) <- runIO day10

  it "Sample" $ do
    sample `shouldBe` ("48384", "11424")

  it "Actual" $ do
    actual `shouldBe` ("53973319680", "1120801500")
