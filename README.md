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

Hegel generates 100 random input pairs and reports the minimal counterexample
if it finds one.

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
