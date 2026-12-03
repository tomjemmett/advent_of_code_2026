module Day03Spec (spec) where

import SpecHelper

spec :: Spec
spec = describe "Day 3" $ do
  (sample, actual) <- runIO day03

  it "Sample" $ do
    sample `shouldBe` ("5", "6")

  it "Actual" $ do
    actual `shouldBe` ("331", "1369")
