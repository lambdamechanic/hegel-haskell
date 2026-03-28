{-# LANGUAGE OverloadedStrings #-}

-- | Conformance binary: generates float values and writes metrics.
module Main (main) where

import qualified Data.Aeson as Aeson
import Data.Aeson (Value (Bool, Number))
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

getDoubleParam :: Map.Map String Value -> String -> Maybe Double
getDoubleParam m k = case Map.lookup k m of
  Just (Number n) -> Just (realToFrac n)
  _ -> Nothing

getBoolParam :: Map.Map String Value -> String -> Maybe Bool
getBoolParam m k = case Map.lookup k m of
  Just (Bool b) -> Just b
  _ -> Nothing

getBoolParamDefault :: Map.Map String Value -> String -> Bool -> Bool
getBoolParamDefault m k def = case Map.lookup k m of
  Just (Bool b) -> b
  _ -> def

-- | Format a float for JSON output. NaN becomes "null", +Inf becomes "1e308",
-- -Inf becomes "-1e308", otherwise show the number.
formatFloat :: Double -> String
formatFloat v
  | isNaN v = "null"
  | isInfinite v = if v > 0 then "1e308" else "-1e308"
  | otherwise = show v

boolStr :: Bool -> String
boolStr True = "true"
boolStr False = "false"

main :: IO ()
main = do
  params <- parseParams
  let minVal = getDoubleParam params "min_value"
  let maxVal = getDoubleParam params "max_value"
  let excludeMin = getBoolParamDefault params "exclude_min" False
  let excludeMax = getBoolParamDefault params "exclude_max" False
  let allowNan = getBoolParam params "allow_nan"
  let allowInf = getBoolParam params "allow_infinity"
  let opts =
        defaultFloatOpts
          { floatMinValue = minVal,
            floatMaxValue = maxVal,
            floatExcludeMin = excludeMin,
            floatExcludeMax = excludeMax,
            floatAllowNan = allowNan,
            floatAllowInfinity = allowInf
          }
  testCases <- getTestCases
  runHegelTest (settings testCases) $ \tc -> do
    v <- draw tc (floats opts)
    writeMetrics
      [ ("value", formatFloat v),
        ("is_nan", boolStr (isNaN v)),
        ("is_infinite", boolStr (isInfinite v))
      ]
