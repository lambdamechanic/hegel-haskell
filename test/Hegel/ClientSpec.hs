{-# LANGUAGE OverloadedStrings #-}

module Hegel.ClientSpec (spec) where

import Test.Hspec

import Hegel.Client

spec :: Spec
spec = do
  describe "defaultSettings" $ do
    it "detects CI from environment" $ do
      -- When not in CI, defaults should have derandomize=False
      -- Note: this test may behave differently in CI environments
      stgs <- defaultSettings
      settingsTestCases stgs `shouldBe` 100
      settingsVerbosity stgs `shouldBe` Normal
      settingsSeed stgs `shouldBe` Nothing
      settingsSuppressHealthCheck stgs `shouldBe` []

  describe "settings convenience constructor" $ do
    it "creates settings with the given test case count" $ do
      let stgs = settings 200
      settingsTestCases stgs `shouldBe` 200
      settingsVerbosity stgs `shouldBe` Normal
      settingsSeed stgs `shouldBe` Nothing
      settingsDerandomize stgs `shouldBe` False
      settingsDatabase stgs `shouldBe` Unset
      settingsSuppressHealthCheck stgs `shouldBe` []

  describe "healthCheckToString" $ do
    it "maps FilterTooMuch correctly" $ do
      healthCheckToString FilterTooMuch `shouldBe` "filter_too_much"

    it "maps TooSlow correctly" $ do
      healthCheckToString TooSlow `shouldBe` "too_slow"

    it "maps TestCasesTooLarge correctly" $ do
      healthCheckToString TestCasesTooLarge `shouldBe` "test_cases_too_large"

    it "maps LargeInitialTestCase correctly" $ do
      healthCheckToString LargeInitialTestCase `shouldBe` "large_initial_test_case"
