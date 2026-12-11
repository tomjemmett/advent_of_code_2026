module Day11Spec (spec) where

import SpecHelper

spec :: Spec
spec = describe "Day 11" $ do
  (sample, actual) <- runIO day11

  it "Sample" $ do
    sample `shouldBe` ("3545", "40")

  it "Actual" $ do
    actual `shouldBe` ("146879098", "142334843696220")
