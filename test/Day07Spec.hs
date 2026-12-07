module Day07Spec (spec) where

import SpecHelper

spec :: Spec
spec = describe "Day 7" $ do
  (sample, actual) <- runIO day07

  it "Sample" $ do
    sample `shouldBe` ("10185,13797", "")

  it "Actual" $ do
    actual `shouldBe` ("15286,14726", "11719,14667")
