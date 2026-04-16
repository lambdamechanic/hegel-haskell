#!/usr/bin/env bash

set -euo pipefail

if [[ $# -lt 1 ]]; then
  echo "usage: $0 [cabal upload flags...] <tarball>" >&2
  exit 1
fi

auth_args=()
if [[ -n "${HACKAGE_TOKEN:-}" ]]; then
  auth_args+=(--token="$HACKAGE_TOKEN")
elif [[ -n "${HACKAGE_USERNAME:-}" && -n "${HACKAGE_PASSWORD:-}" ]]; then
  auth_args+=(--username="$HACKAGE_USERNAME" --password="$HACKAGE_PASSWORD")
else
  echo "Set HACKAGE_TOKEN or both HACKAGE_USERNAME and HACKAGE_PASSWORD." >&2
  exit 1
fi

cabal upload "${auth_args[@]}" "$@"
