# AUTOMATON Canonical Extraction Plan

## Goal
Extract the smallest truthful architecture into three lanes without deleting history:
- `kernel-only`
- `projection-only`
- `archive-only`

## Target Reading
- Kernel authority candidate:
  - `evolutions/advanced-automaton/advanced-automaton.ts`
  - `automaton-kernel.seed.jsonl`
  - `automaton-kernel.jsonl`
  - `automaton.jsonl` (operational, mutable)
  - minimal runtime wrappers (`scripts/run-automaton.sh`, one server entry)
- Projection candidate:
  - `ui/` (selected stable components/services only)
  - JSONL/Canvas viewers/parsers
- Archive candidate:
  - duplicate docs/reports/logs/dist outputs
  - embedded sibling repos not in canonical runtime path

## Non-Negotiable Rules
- Do not mutate canonical meaning while extracting.
- Preserve genealogy (hash/manifest receipts per move).
- Do not merge sibling repos into kernel.
- Do not treat UI as authority.
- Fail closed on ambiguous ownership.

## Phase 0: Freeze Snapshot
1. Generate inventory receipt:
   - file list + sha256 digest manifest for current tree.
2. Capture gate baseline:
   - `npm run -s type-check`
   - note current unit test failure (`jest/ts-jest` mismatch).
3. Write extraction ledger file in `docs/PRODUCTION-AUDIT/` recording every moved path.

Exit criterion:
- Frozen manifest + baseline gate record committed.

## Phase 1: Carve Kernel Lane
Create `extraction/kernel/` (or separate repo) with only:
- Runtime core:
  - `evolutions/advanced-automaton/advanced-automaton.ts`
  - required runtime helpers only
- Canonical artifacts:
  - `automaton-kernel.seed.jsonl`
  - `automaton-kernel.jsonl`
  - `automaton.jsonl`
  - `r5rs-canvas-engine.scm` (as declarative companion)
- Minimal scripts:
  - `scripts/run-automaton.sh`
  - deterministic replay bridge scripts:
    - `scripts/golden-replay.sh`
    - `scripts/append-to-port-matroid.sh`
    - `scripts/emit-port-matroid-envelope-demo.js`
    - `golden/ulp-producer/*`

Required reductions:
- Pick one server entrypoint only (recommend modular `src/server/*` OR `ui-server.ts`, not both).
- Remove projection dependencies from kernel lane.

Kernel gates (must pass before proceeding):
- Type-check pass.
- Golden replay pass.
- Determinism note: remove/contain nondeterminism (`Math.random()`, `Date.now()`) from canonical replay path, or mark path advisory.

## Phase 2: Carve Projection Lane
Create `extraction/projection/` with:
- `ui/` selected stable surfaces
- read-only adapters to kernel artifacts
- JSONL/Canvas render/editor tooling

Rules:
- Projection emits advisory artifacts only.
- No direct canonical state mutation APIs.
- Keep metaverse components marked as `projection` unless proven authoritative.

Projection gates:
- UI build passes.
- Smoke e2e for core tabs/routes.
- Contract check: no authority mutation endpoint reachable from UI-only lane.

## Phase 3: Archive Lane
Create `extraction/archive/` for:
- `dist/`, `ui/dist/`, test artifacts (`playwright-report`, `test-results`), logs
- milestone/status docs (`COMPLETE`, `FINAL`, `READY`, `SUMMARY`) not tied to executable gates
- embedded sibling repos from parent runtime path:
  - `meta-log/`
  - `meta-log-db/`
  - `template-projector/`
  - `speak-generate-templates/`

Rules:
- Archive is queryable, not runnable by default.
- Keep provenance metadata and source references intact.

## Phase 4: Sibling Contracts
For each embedded sibling, create explicit contract docs:
- `inputs`
- `outputs`
- `authority class` (authoritative/advisory)
- `determinism claim`
- `integration boundary`

Minimum immediate contracts:
- `automaton <-> port-matroid`
- `automaton <-> metaverse-kit` [inferred lineage contract]
- `automaton <-> meta-log-db` (if retained)

## Phase 5: Canonical Index
Add one index file:
- `docs/PRODUCTION-AUDIT/AUTOMATON-CANONICAL-INDEX.md`

Include:
- Canonical kernel paths
- Canonical projection paths
- Archived paths
- Explicit “must not be treated as authority” list

## Quick Start (Minimal High-Value Sequence)
1. Freeze snapshot and baseline gates.
2. Resolve server-entrypoint duplication (single canonical backend path).
3. Isolate kernel package with seed/kernel artifacts + replay scripts.
4. Mark UI lane projection-only and remove authority writes.
5. Move generated/test artifacts and overclaim docs to archive lane.

## Highest-Risk Conflations To Avoid
- UI state becoming runtime truth.
- Dist output being treated as source of truth.
- Embedded sibling repos treated as one kernel.
- Generated metaverse artifacts treated as canonical protocol state.

## First Concrete Next Step
Execute Phase 0 and produce:
- `AUTOMATON-EXTRACTION-LEDGER.md`
- `AUTOMATON-FROZEN-MANIFEST.sha256`
- `AUTOMATON-BASELINE-GATES.md`
