{-# LANGUAGE OverloadedStrings #-}

-- | Conformance binary: generates hash maps (dicts) and writes metrics.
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

getIntParamDefault :: Map.Map String Value -> String -> Int -> Int
getIntParamDefault m k def = case Map.lookup k m of
  Just (Number n) -> round n
  _ -> def

intOrNull :: Maybe Int -> String
intOrNull Nothing = "null"
intOrNull (Just n) = show n

main :: IO ()
main = do
  params <- parseParams
  let minSize = getIntParamDefault params "min_size" 0
  let maxSize = getIntParamDefault params "max_size" 10
  let keyType = case Map.lookup "key_type" params of
        Just (Aeson.String t) -> t
        _ -> "integer"
  let minKey = getIntParamDefault params "min_key" (-1000)
  let maxKey = getIntParamDefault params "max_key" 1000
  let minValue = getIntParamDefault params "min_value" (-1000)
  let maxValue = getIntParamDefault params "max_value" 1000
  testCases <- getTestCases
  if keyType == "string"
    then runHegelTest (settings testCases) $ \tc -> do
      let keyGen = text (Just 1) (Just 10)
      let valGen = integers (Just minValue) (Just maxValue)
      let mapGen = hashmaps keyGen valGen (Just minSize) (Just maxSize)
      pairs <- draw tc mapGen
      let len = length pairs
      let vals = map snd pairs
      let minVal = if null vals then Nothing else Just (minimum vals)
      let maxVal = if null vals then Nothing else Just (maximum vals)
      writeMetrics
        [ ("size", show len),
          ("min_key", "null"),
          ("max_key", "null"),
          ("min_value", intOrNull minVal),
          ("max_value", intOrNull maxVal)
        ]
    else runHegelTest (settings testCases) $ \tc -> do
      let keyGen = integers (Just minKey) (Just maxKey)
      let valGen = integers (Just minValue) (Just maxValue)
      let mapGen = hashmaps keyGen valGen (Just minSize) (Just maxSize)
      pairs <- draw tc mapGen
      let len = length pairs
      let keys = map fst pairs
      let vals = map snd pairs
      let minKeyResult = if null keys then Nothing else Just (minimum keys)
      let maxKeyResult = if null keys then Nothing else Just (maximum keys)
      let minValResult = if null vals then Nothing else Just (minimum vals)
      let maxValResult = if null vals then Nothing else Just (maximum vals)
      writeMetrics
        [ ("size", show len),
          ("min_key", intOrNull minKeyResult),
          ("max_key", intOrNull maxKeyResult),
          ("min_value", intOrNull minValResult),
          ("max_value", intOrNull maxValResult)
        ]
