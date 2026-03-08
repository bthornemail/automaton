# automaton-kernel extraction (Phase 1)

This directory is the Phase 1 `kernel-only` lane carved from the `automaton` repository.

Scope rules applied:
- Included runtime core from `evolutions/*-automaton`.
- Included canonical artifacts (`automaton-kernel.seed.jsonl`, `automaton-kernel.jsonl`, `automaton.jsonl`, `r5rs-canvas-engine.scm`).
- Included deterministic replay bridge scripts and golden fixtures.
- Included one backend entrypoint path only: `ui-server-refactored.ts` with `src/server/*`.
- Excluded UI/projection surfaces (`ui/`, `template-projector/`, `speak-generate-templates/`) and archive noise.

Notes:
- This lane preserves implementation semantics of copied files.
- Root launchers `continuous-automaton.ts` and `ollama-automaton.ts` are path-adjusted copies so `scripts/run-automaton.sh` works in this directory.
- `ui-server-refactored.ts` still depends on non-kernel modules outside this lane; treat server startup as partial until dependency closure is explicitly carved.
