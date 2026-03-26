# Hegel for Haskell

export PATH := env("HOME") + "/.ghcup/bin:" + env("PATH")

# Build everything.
build:
    cabal build all

# Run tests.
test:
    cabal test all

# Run conformance tests against the Hegel conformance framework.
conformance:
    #!/usr/bin/env bash
    set -euo pipefail
    export PATH="$HOME/.ghcup/bin:$PATH"
    cabal build test-booleans test-integers test-floats test-text test-binary test-lists test-sampled-from test-hashmaps
    # Create bin directory with symlinks to conformance binaries
    mkdir -p bin/conformance
    for name in test-booleans test-integers test-floats test-text test-binary test-lists test-sampled-from test-hashmaps; do
        bin_path=$(cabal list-bin "$name" 2>/dev/null)
        ln -sf "$bin_path" "bin/conformance/$name"
    done
    # Run Python conformance tests
    cd conformance && python3 -m pytest test_conformance.py -v

# Full CI check.
check: test conformance
