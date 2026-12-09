module Day09Spec (spec) where

import SpecHelper

spec :: Spec
spec = describe "Day 9" $ do
  (sample, actual) <- runIO day09

  it "Sample" $ do
    sample `shouldBe` ("290521", "662985")

  it "Actual" $ do
    actual `shouldBe` ("8071106047", "8727748322")
