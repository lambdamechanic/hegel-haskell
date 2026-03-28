{-# LANGUAGE OverloadedStrings #-}

-- | Conformance binary: generates binary byte strings and writes metrics.
module Main (main) where

import qualified Data.Aeson as Aeson
import Data.Aeson (Value (Number))
import qualified Data.ByteString as BS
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

main :: IO ()
main = do
  params <- parseParams
  let minSize = getIntParam params "min_size"
  let maxSize = getIntParam params "max_size"
  testCases <- getTestCases
  runHegelTest (settings testCases) $ \tc -> do
    b <- draw tc (binary minSize maxSize)
    writeMetrics [("length", show (BS.length b))]
