module Day01Spec (spec) where

import SpecHelper

spec :: Spec
spec = describe "Day 1" $ do
  (sample, actual) <- runIO day01

  it "Sample" $ do
    sample `shouldBe` ("193050", "186276")

  it "Actual" $ do
    actual `shouldBe` ("104035328", "485695285")
