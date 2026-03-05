#!/usr/bin/env bash
set -euo pipefail

# Producer append wrapper: automaton facts -> seam envelopes -> port-matroid store.

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

if [ "$#" -ne 2 ]; then
  echo "usage: append-to-port-matroid.sh <input.jsonl> <store-dir>" >&2
  exit 2
fi

in="$1"
store="$2"

tmpdir="$(mktemp -d)"
trap 'rm -rf "$tmpdir"' EXIT

events="$tmpdir/automaton.events.ndjson"

node "$ROOT/scripts/emit-port-matroid-envelope-demo.js" \
  --input "$in" \
  --limit 1000000 \
  --keys type,currentState,text \
  --advance-per-line 1 \
  >"$events"

(cd "$ROOT/../port-matroid" && cabal -v0 run port-matroid-tool -- append-envelope "$store" "$events" >/dev/null)
