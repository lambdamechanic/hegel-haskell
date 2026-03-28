{-# LANGUAGE OverloadedStrings #-}

-- | Conformance binary: generates text values and writes metrics.
module Main (main) where

import qualified Data.Aeson as Aeson
import Data.Aeson (Value (Number))
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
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
    t <- draw tc (text minSize maxSize)
    -- T.length counts Unicode codepoints
    writeMetrics [("length", show (T.length t))]
