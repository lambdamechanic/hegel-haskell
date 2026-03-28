{-# LANGUAGE OverloadedStrings #-}

-- | Conformance binary: generates lists of integers and writes metrics.
--
-- Uses filtered elements (CompositeList path) so that new_collection and
-- collection_more commands are sent -- required for error-mode conformance
-- tests (stop_test_on_collection_more, stop_test_on_new_collection).
module Main (main) where

import qualified Data.Aeson as Aeson
import Data.Aeson (Value (Number))
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import Hegel
import System.Environment (getArgs)

parseParams :: IO (Map.Map String Value)
parseParams = do
  args <- getArgs
  case args of
    (s : _) -> case Aeson.decode (LBS.pack s) of
      Just m -> pure m
      Nothing -> pure Map.empty
    _ -> pure Map.empty

getIntParam :: Map.Map String Value -> String -> Maybe Int
getIntParam m k = case Map.lookup k m of
  Just (Number n) -> Just (round n)
  _ -> Nothing

intOrNull :: Maybe Int -> String
intOrNull Nothing = "null"
intOrNull (Just n) = show n

main :: IO ()
main = do
  params <- parseParams
  let minSize = getIntParam params "min_size"
  let maxSize = getIntParam params "max_size"
  let minVal = getIntParam params "min_value"
  let maxVal = getIntParam params "max_value"
  testCases <- getTestCases
  runHegelTest (settings testCases) $ \tc -> do
    -- Use gfilter (const True) to force the CompositeList path, which sends
    -- new_collection and collection_more commands. This is required so that
    -- the error-mode conformance tests (stop_test_on_collection_more,
    -- stop_test_on_new_collection) work correctly.
    let elemGen = gfilter (const True) (integers minVal maxVal)
    let listGen = lists elemGen minSize maxSize
    items <- draw tc listGen
    let len = length items
    let minElem = if null items then Nothing else Just (minimum items)
    let maxElem = if null items then Nothing else Just (maximum items)
    writeMetrics
      [ ("size", show len),
        ("min_element", intOrNull minElem),
        ("max_element", intOrNull maxElem)
      ]
