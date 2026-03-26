"""Conformance tests for Hegel for Haskell."""

from pathlib import Path

import pytest
from hegel.conformance import (
    BinaryConformance,
    BooleanConformance,
    DictConformance,
    EmptyTestConformance,
    ErrorResponseConformance,
    FloatConformance,
    IntegerConformance,
    ListConformance,
    SampledFromConformance,
    StopTestOnCollectionMoreConformance,
    StopTestOnGenerateConformance,
    StopTestOnMarkCompleteConformance,
    StopTestOnNewCollectionConformance,
    TextConformance,
    run_conformance_tests,
)

# Path to built conformance binaries (symlinked by justfile)
BINARY_DIR = Path(__file__).parent.parent / "bin" / "conformance"


def binary(name: str) -> Path:
    return BINARY_DIR / name


def test_conformance(subtests: pytest.Subtests) -> None:
    tests = [
        BooleanConformance(binary("test-booleans")),
        IntegerConformance(binary("test-integers"), min_value=-(2**62), max_value=2**62 - 1),
        FloatConformance(binary("test-floats")),
        TextConformance(binary("test-text")),
        BinaryConformance(binary("test-binary")),
        ListConformance(binary("test-lists"), min_value=-1000, max_value=1000),
        SampledFromConformance(binary("test-sampled-from")),
        DictConformance(binary("test-hashmaps")),
        # Error handling
        StopTestOnGenerateConformance(binary("test-booleans")),
        StopTestOnMarkCompleteConformance(binary("test-booleans")),
        StopTestOnCollectionMoreConformance(binary("test-lists")),
        StopTestOnNewCollectionConformance(binary("test-lists")),
        ErrorResponseConformance(binary("test-booleans")),
        EmptyTestConformance(binary("test-booleans")),
    ]

    run_conformance_tests(tests, subtests)
