module Day02Spec (spec) where

import SpecHelper

spec :: Spec
spec = describe "Day 2" $ do
  (sample, actual) <- runIO day02

  it "Sample" $ do
    sample `shouldBe` ("16", "25")

  it "Actual" $ do
    actual `shouldBe` ("3362", "5509")
