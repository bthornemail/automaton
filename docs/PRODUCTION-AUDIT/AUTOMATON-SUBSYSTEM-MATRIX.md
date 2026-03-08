# AUTOMATON Subsystem Matrix

Subsystem | Path | Core? | Runnable? | Tested? | Projection-only? | Generated? | Duplicated? | Relevant to current stack? | Notes
---|---|---|---|---|---|---|---|---|---
src | `src/` | partial | yes | partial | no | no | partial | yes | Contains modular server/auth/routes/services; overlaps `ui-server.ts` path.
ui | `ui/` | partial | yes | partial | yes | partial | partial | yes | Main projection/editor shell; very large feature surface.
main.ts | `main.ts` | no | yes | no | no | no | no | no | Standalone parser/extractor path, not primary runtime.
ui-server.ts | `ui-server.ts` | partial | yes | partial | no | no | yes | yes | Main configured backend entry in `package.json`.
ui-server-refactored.ts | `ui-server-refactored.ts` | partial | yes | no | no | no | yes | yes | Thin entry to `src/server`; partial migration state.
r5rs-canvas-engine.scm | `r5rs-canvas-engine.scm` | partial | partial | no | no | no | no | yes | Rich Scheme corpus, integration mostly indirect [inferred].
meta-log | `meta-log/` | no | yes | partial | no | partial | yes | partial | Embedded sibling repo with own `.git`; not clean in-process kernel.
meta-log-db | `meta-log-db/` | no | yes | partial | no | partial | yes | yes | Embedded sibling repo with own `.git`; likely mine/extract candidate.
template-projector | `template-projector/` | no | yes | partial | yes | partial | yes | partial | Separate projector package/artifacts inside repo.
speak-generate-templates | `speak-generate-templates/` | no | yes | partial | yes | partial | yes | partial | Separate app with own `.git`.
examples | `examples/` | no | yes | no | yes | partial | yes | yes | Fixture-like CanvasL/JSONL examples and duplicated `.txt` mirrors.
evolutions | `evolutions/` | yes | yes | partial | no | no | partial | yes | Contains strongest runtime logic plus experiments.
scripts | `scripts/` | partial | yes | partial | no | no | partial | yes | Includes replay-hash golden bridge + many utility scripts.
docs | `docs/` | no | no | no | partial | no | yes | partial | Large architecture/history corpus with overclaim noise.
k8s | `k8s/` | no | partial | no | no | no | yes | partial | Multiple deployment variants; not one canonical path.
monitoring | `monitoring/` | no | partial | no | no | no | partial | partial | Prometheus/Grafana configs exist, deployment cohesion partial.
dist | `dist/` | no | partial | no | no | yes | yes | no | Generated build output committed to repo.
tests | `tests/` | no | partial | partial | no | no | partial | yes | Coverage intent exists; current Jest/ts-jest mismatch breaks unit runs.
playwright-report | `playwright-report/` | no | no | no | no | yes | yes | no | Committed test artifact.
test-results | `test-results/` | no | no | no | no | yes | yes | no | Committed transient e2e artifacts (videos/screens).
