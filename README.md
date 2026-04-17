# Hegel for Haskell

Hegel is a property-based testing library for Haskell. Hegel is based on
[Hypothesis](https://github.com/hypothesisworks/hypothesis), using the
[Hegel](https://hegel.dev/) protocol.

## Install Hegel

Add `hegel` to your `.cabal` file's `build-depends`.

You will need [`uv`](https://docs.astral.sh/uv/) installed and on your PATH.

## Quick start

```haskell
import Hegel

main :: IO ()
main = runHegelTest_ $ \tc -> do
  a <- draw tc (integers def { rangeMin = Just (-1000), rangeMax = Just 1000 })
  b <- draw tc (integers def { rangeMin = Just (-1000), rangeMax = Just 1000 })
  assert (a + b == b + a) "addition should be commutative"
```

By default, Hegel generates 100 random input pairs and reports the minimal
counterexample if it finds one.

## Example failure output

If a property is wrong:

```haskell
import Hegel

main :: IO ()
main = runHegelTest_ $ \tc -> do
  n <- draw tc (integers def { rangeMin = Just 0, rangeMax = Just 100 })
  assert (n == 0) ("expected zero, got n = " ++ show n)
```

you will see output like:

```text
expected zero, got n = 1
CallStack (from HasCallStack):
  assert, called at Main.hs:13:7 in main:Main
```

The exact path and stack formatting depend on how you run the program, but the
reported value should be the smallest failing example and the call site should
point at the failed `assert`.

If you need to customize the number of test cases or other settings, use
`runHegelTest` with a settings modifier:

```haskell
main :: IO ()
main =
  runHegelTest
    (\settings -> settings { settingsTestCases = 500 })
    $ \tc -> do
      n <- draw tc (integers def)
      assert (n >= 0) "expected a non-negative integer"
```

`runHegelTest_` is just shorthand for `runHegelTest id`.

## Test framework integration

`runHegelTest` throws exceptions on failure, so it works with any test
framework out of the box:

```haskell
-- With Hspec
it "addition is commutative" $ runHegelTest_ $ \tc -> do
  x <- draw tc (integers def)
  y <- draw tc (integers def)
  x + y `shouldBe` y + x

-- With Tasty/HUnit
testCase "addition is commutative" $ runHegelTest_ $ \tc -> do
  x <- draw tc (integers def)
  y <- draw tc (integers def)
  assertEqual "" (x + y) (y + x)
```

## Development

```bash
just build       # Build everything
just test        # Run unit tests
just conformance # Run cross-language conformance tests
just check       # Full CI: test + conformance
```

## Releases

After `CI` passes on `main`, GitHub Actions will publish the version from
`hegel.cabal` to Hackage and upload Haddock documentation.

Before enabling that workflow, add either:

- `HACKAGE_TOKEN`
- `HACKAGE_USERNAME` and `HACKAGE_PASSWORD`

Once the current `main` version has been published on Hackage, PRs intended
for merge to `main` must bump `version:` in `hegel.cabal`. The release
workflow skips uploads for versions that are already on Hackage, which makes
reruns safe. Version collisions are caught during PR CI so the package
version is bumped before merge.
