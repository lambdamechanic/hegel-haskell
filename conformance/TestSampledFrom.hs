{-# LANGUAGE OverloadedStrings #-}

-- | Conformance binary: generates sampled_from values and writes metrics.
module Main (main) where

import qualified Data.Aeson as Aeson
import Data.Aeson (Value (..))
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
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

getIntArray :: Map.Map String Value -> String -> [Int]
getIntArray m k = case Map.lookup k m of
  Just v -> fromMaybe [] (Aeson.parseMaybe Aeson.parseJSON v)
  Nothing -> []

main :: IO ()
main = do
  params <- parseParams
  let options = getIntArray params "options"
  testCases <- getTestCases
  runHegelTest (settings testCases) $ \tc -> do
    v <- draw tc (sampledFrom options)
    writeMetrics [("value", show v)]
