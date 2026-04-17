#!/usr/bin/env bash

set -euo pipefail

cleanup_paths=()

cleanup() {
  local path
  for path in "${cleanup_paths[@]}"; do
    [[ -n "$path" && -e "$path" ]] && rm -f "$path"
  done
}

duplicate_upload_error() {
  local output_file=$1
  grep -qiE '\(409\): Conflict|version already exists|already been uploaded' "$output_file"
}

trap cleanup EXIT

if [[ $# -lt 1 ]]; then
  echo "usage: $0 [cabal upload flags...] <tarball>" >&2
  exit 1
fi

if [[ -n "${HACKAGE_TOKEN:-}" ]]; then
  cabal_config="$(mktemp)"
  cleanup_paths+=("$cabal_config")
  chmod 600 "$cabal_config"
  cabal --config-file="$cabal_config" user-config init --force
  printf 'token: %s\n' "$HACKAGE_TOKEN" >>"$cabal_config"
  upload_cmd=(cabal --config-file="$cabal_config")
elif [[ -n "${HACKAGE_USERNAME:-}" && -n "${HACKAGE_PASSWORD:-}" ]]; then
  cabal_config="$(mktemp)"
  cleanup_paths+=("$cabal_config")
  chmod 600 "$cabal_config"
  cabal --config-file="$cabal_config" user-config init --force
  printf 'username: %s\n' "$HACKAGE_USERNAME" >>"$cabal_config"
  printf 'password: %s\n' "$HACKAGE_PASSWORD" >>"$cabal_config"
  upload_cmd=(cabal --config-file="$cabal_config")
else
  echo "Set HACKAGE_TOKEN or both HACKAGE_USERNAME and HACKAGE_PASSWORD." >&2
  exit 1
fi

upload_output="$(mktemp)"
cleanup_paths+=("$upload_output")

# PR CI enforces version bumps separately; duplicate uploads here are only for
# idempotent release reruns on main.
if ! "${upload_cmd[@]}" upload "$@" >"$upload_output" 2>&1; then
  cat "$upload_output" >&2
  if duplicate_upload_error "$upload_output"; then
    echo "Upload already exists on Hackage; treating this rerun as a no-op." >&2
    exit 0
  fi
  exit 1
fi

cat "$upload_output"
