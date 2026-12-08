module Day08Spec (spec) where

import SpecHelper

spec :: Spec
spec = describe "Day 8" $ do
  (sample, actual) <- runIO day08

  it "Sample" $ do
    sample `shouldBe` ("dceacbed", "edebcaac")

  it "Actual" $ do
    actual `shouldBe` ("gvhjrvqpmrhjqpmg", "qvrmgjqpmgvhjqpr")
