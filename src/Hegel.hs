-- | Hegel is a property-based testing library for Haskell. Hegel is based on
-- <https://github.com/hypothesisworks/hypothesis Hypothesis>, using the
-- <https://hegel.dev/ Hegel> protocol.
--
-- = Getting started
--
-- @
-- import Hegel
--
-- main :: IO ()
-- main = 'runHegelTest_' $ \\tc -> do
--   n <- 'draw' tc ('integers' Nothing Nothing)
--   assert (n == n)
-- @
module Hegel
  ( -- * Running tests
    runHegelTest,
    runHegelTest_,
    TestCase,
    Settings (..),
    defaultSettings,
    settings,
    HealthCheck (..),
    Verbosity (..),
    Database (..),

    -- * Drawing values
    draw,
    assume,
    note,
    target,

    -- * Generators
    Generator,
    gmap,
    flatMap,
    gfilter,

    -- ** Primitives
    booleans,
    integers,
    floats,
    FloatOpts (..),
    defaultFloatOpts,
    text,
    binary,
    just,

    -- ** Collections
    lists,
    hashmaps,

    -- ** Combinators
    sampledFrom,
    oneOf,
    optional,
    tuples2,
    tuples3,
    tuples4,
    ipAddresses,
    ipv4Addresses,
    ipv6Addresses,

    -- ** Formats
    emails,
    urls,
    domains,
    dates,
    times,
    datetimes,
    fromRegex,

    -- * Conformance helpers
    getTestCases,
    writeMetrics,

    -- * Exceptions
    AssumeRejected (..),
    DataExhausted (..),
    HegelTestFailure (..),
  )
where

import Hegel.Client
  ( AssumeRejected (AssumeRejected),
    DataExhausted (DataExhausted),
    Database (DatabasePath, Disabled, Unset),
    HealthCheck (FilterTooMuch, LargeInitialTestCase, TestCasesTooLarge, TooSlow),
    HegelTestFailure (HegelTestFailure),
    Settings
      ( Settings,
        settingsDatabase,
        settingsDerandomize,
        settingsSeed,
        settingsSuppressHealthCheck,
        settingsTestCases,
        settingsVerbosity
      ),
    TestCase,
    Verbosity (Debug, Normal, Quiet, Verbose),
    assume,
    defaultSettings,
    note,
    settings,
    target,
  )
import Hegel.Conformance (getTestCases, writeMetrics)
import Hegel.Generator (Generator, draw, flatMap, gfilter, gmap)
import Hegel.Generator.Collections (hashmaps, lists)
import Hegel.Generator.Combinators
  ( ipAddresses,
    oneOf,
    optional,
    sampledFrom,
    tuples2,
    tuples3,
    tuples4,
  )
import Hegel.Generator.Primitives
  ( FloatOpts
      ( FloatOpts,
        floatAllowInfinity,
        floatAllowNan,
        floatExcludeMax,
        floatExcludeMin,
        floatMaxValue,
        floatMinValue
      ),
    binary,
    booleans,
    dates,
    datetimes,
    defaultFloatOpts,
    domains,
    emails,
    floats,
    fromRegex,
    integers,
    ipv4Addresses,
    ipv6Addresses,
    just,
    text,
    times,
    urls,
  )
import Hegel.Session (runHegelTest, runHegelTest_)
