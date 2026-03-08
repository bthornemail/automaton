# AUTOMATON Extraction Ledger

## Ledger Metadata
- Created (UTC): 2026-03-07T12:45:08Z
- Repo root: "/home/main/devops/automaton"
- Baseline commit: c509f0513447d8ac7f6c5681e0ddfaba6296a63a
- Mode: Phase 0 freeze (no architecture-moving edits yet)

## Entries
1. Timestamp (UTC): 2026-03-07T12:45:08Z
- Action: Created Phase 0 directory-scoped audit artifacts.
- Paths:
  - `docs/PRODUCTION-AUDIT/AUTOMATON-FROZEN-MANIFEST.sha256`
  - `docs/PRODUCTION-AUDIT/AUTOMATON-BASELINE-GATES.md`
  - `docs/PRODUCTION-AUDIT/AUTOMATON-EXTRACTION-LEDGER.md`
- Intent: Establish fail-closed extraction baseline before any lane carving.

2. Timestamp (UTC): 2026-03-07T12:45:08Z
- Action: Captured worktree status snapshot.
- Paths:
  - `docs/PRODUCTION-AUDIT/AUTOMATON-WORKTREE-STATUS.txt`
- Notes: Existing modifications include nested sibling paths and untracked audit docs.

3. Timestamp (UTC): 2026-03-07T12:45:08Z
- Action: Recorded gate evidence logs.
- Paths:
  - `docs/PRODUCTION-AUDIT/_phase0-type-check.log`
  - `docs/PRODUCTION-AUDIT/_phase0-type-check.exit`
  - `docs/PRODUCTION-AUDIT/_phase0-test-unit.log`
  - `docs/PRODUCTION-AUDIT/_phase0-test-unit.exit`
- Notes: Unit test baseline failure captured explicitly; not repaired in freeze phase.

## Next Extraction Operation (Planned)
- Resolve single canonical backend entrypoint (choose `ui-server.ts` or `src/server/*` path).
- Only after that, carve kernel/projection/archive lanes.
