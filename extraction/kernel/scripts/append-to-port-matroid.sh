#!/usr/bin/env bash
set -euo pipefail

# Producer append wrapper: automaton facts -> seam envelopes -> port-matroid store.

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
PORT_MATROID_DIR=""
for cand in "$ROOT/../port-matroid" "$ROOT/../../port-matroid" "$ROOT/../../../port-matroid"; do
  if [ -d "$cand" ]; then
    PORT_MATROID_DIR="$cand"
    break
  fi
done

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

if [ -z "$PORT_MATROID_DIR" ]; then
  echo "port-matroid directory not found near $ROOT" >&2
  exit 1
fi

(cd "$PORT_MATROID_DIR" && cabal -v0 run port-matroid-tool -- append-envelope "$store" "$events" >/dev/null)
