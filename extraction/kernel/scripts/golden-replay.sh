#!/usr/bin/env bash
set -euo pipefail

# Golden replay lock for automaton Producer adapter.
#
# Verifies:
# - permuted input (JSON key order differences) produces the same replay hash
# - the replay hash matches the committed golden value

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
PORT_MATROID_DIR=""
for cand in "$ROOT/../port-matroid" "$ROOT/../../port-matroid" "$ROOT/../../../port-matroid"; do
  if [ -d "$cand" ]; then
    PORT_MATROID_DIR="$cand"
    break
  fi
done

tmpdir="$(mktemp -d)"
trap 'rm -rf "$tmpdir"' EXIT

store1="$tmpdir/pm-store-automaton-1"
store2="$tmpdir/pm-store-automaton-2"

in1="$ROOT/golden/ulp-producer/mini.jsonl"
in2="$ROOT/golden/ulp-producer/mini.permuted.jsonl"

"$ROOT/scripts/append-to-port-matroid.sh" "$in1" "$store1"
"$ROOT/scripts/append-to-port-matroid.sh" "$in2" "$store2"

if [ -z "$PORT_MATROID_DIR" ]; then
  echo "port-matroid directory not found near $ROOT" >&2
  exit 1
fi

h1="$(cd "$PORT_MATROID_DIR" && cabal -v0 run port-matroid-tool -- replay-hash "$store1" | tr -d '\n')"
h2="$(cd "$PORT_MATROID_DIR" && cabal -v0 run port-matroid-tool -- replay-hash "$store2" | tr -d '\n')"

if [ "$h1" != "$h2" ]; then
  echo "automaton permuted fixture replay hash mismatch: $h1 != $h2" >&2
  exit 1
fi

want="$(cat "$ROOT/golden/ulp-producer/mini.replay-hash" | tr -d '\n')"
if [ "$h1" != "$want" ]; then
  echo "automaton golden replay hash mismatch: expected $want got $h1" >&2
  exit 1
fi

echo "ok automaton golden replay hash $h1"
