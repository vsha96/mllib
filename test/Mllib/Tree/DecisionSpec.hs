module Mllib.Tree.DecisionSpec where

import Test.Hspec

import Mllib.Types

import Mllib.Tree.Decision

spec :: Spec
spec = do

  let
    x = [[1], [2], [3], [4]]
    y = [0, 1, 2, 3]
    -- fitting model
    tree = fitDecisionTree treeSetup (map vector x) y
    -- tests
    x_test0 = [vector [0]]
    x_test1 = map vector [[1.6], [3.3]]
    x_test2 = [vector [10]]

  describe "Decision Tree" $ do
    it "performs classification" $ do
      (predict tree x_test0) `shouldBe` [0]
      (predict tree x_test1) `shouldBe` [1, 2]
      (predict tree x_test2) `shouldBe` [3]

    it "predicts the majority class when all feature values are equal" $ do
      let samples = replicate 3 (vector [5])
          model = fitDecisionTree treeSetup samples [0, 0, 1]
      predict model samples `shouldBe` [0, 0, 0]

    it "finds a separating feature even when another feature is constant" $ do
      let targets = [0, 0, 1, 1]
          check rows = do
            let samples = map vector rows
                model = fitDecisionTree treeSetup samples targets
            predict model samples `shouldBe` targets
      check [[5, 0], [5, 0], [5, 1], [5, 1]]
      check [[0, 5], [0, 5], [1, 5], [1, 5]]

    it "separates adjacent Doubles when their midpoint rounds to the lower value" $ do
      let samples = map vector [[1], [1 + encodeFloat 1 (-52)]]
          model = fitDecisionTree treeSetup samples [0, 1]
      predict model samples `shouldBe` [0, 1]
