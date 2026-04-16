{-# LANGUAGE OverloadedStrings #-}

module Hegel.IntegrationSpec (spec) where

import Control.Monad (when)
import Test.Hspec

import Hegel

spec :: Spec
spec = do
  describe "E2E: simple passing test" $ do
    it "integers are self-equal" $ do
      runHegelTest (settings 10) $ \tc -> do
        n <- draw tc (integers def)
        when (n /= n) $
          error "integer not equal to itself"

  describe "E2E: simple failing test" $ do
    it "catches HegelTestFailure" $ do
      let action = runHegelTest (settings 10) $ \tc -> do
            _ <- draw tc (integers def { rangeMin = Just 0, rangeMax = Just 100 })
            error "deliberate failure"
      action `shouldThrow` anyException

  describe "E2E: assume" $ do
    it "assume True does not reject" $ do
      runHegelTest (settings 10) $ \tc -> do
        n <- draw tc (integers def)
        assume tc True
        when (n /= n) $
          error "unreachable"

    it "assume False rejects the test case" $ do
      -- All test cases are rejected, but the test should still complete
      -- (it just won't find any valid cases, which is fine for low counts)
      runHegelTest (settings 5) $ \tc -> do
        n <- draw tc (integers def { rangeMin = Just 0, rangeMax = Just 100 })
        assume tc (n > 50)
        -- If we get here, n > 50 holds
        pure ()

  describe "E2E: draw multiple types" $ do
    it "draws booleans, integers, floats, text, and binary" $ do
      runHegelTest (settings 10) $ \tc -> do
        _ <- draw tc booleans
        _ <- draw tc (integers def { rangeMin = Just 0, rangeMax = Just 100 })
        _ <-
          draw
            tc
            ( floats def
                { floatBounds =
                    RangeOpts
                      { rangeMin = Just 0.0,
                        rangeMax = Just 1.0
                      }
                }
            )
        _ <- draw tc (text def { rangeMax = Just 50 })
        _ <- draw tc (binary def { rangeMax = Just 50 })
        pure ()

  describe "E2E: note and target" $ do
    it "note records a message without failure" $ do
      runHegelTest (settings 5) $ \tc -> do
        n <- draw tc (integers def)
        note tc ("Generated value: " ++ show n)
        pure ()

    it "target guides the search" $ do
      runHegelTest (settings 10) $ \tc -> do
        n <- draw tc (integers def { rangeMin = Just 0, rangeMax = Just 1000 })
        target tc (fromIntegral n) "maximize n"
        pure ()
