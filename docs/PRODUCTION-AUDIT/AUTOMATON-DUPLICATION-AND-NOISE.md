# AUTOMATON Duplication And Noise

## Cluster 1
Cluster:
Dist/source duplication

Members:
`dist/`, `ui/dist/`, source trees (`src/`, `ui/src/`, root `*.ts`)

What overlaps:
Compiled JS/d.ts/sourcemaps duplicate source logic and can be mistaken for authoritative runtime code.

Which appears strongest:
Source trees (`src/`, `ui/src/`, `evolutions/*`, root TS files).

Which appears historical/noisy:
Committed `dist/` and `ui/dist/` build output snapshots.

Safe consolidation recommendation:
Treat all build outputs as generated artifacts; move to CI/release artifacts, not source control truth.

Unsafe conflations to avoid:
Do not treat `dist/ui-server.js` as canonical over `ui-server.ts`/`src/server/*`.

## Cluster 2
Cluster:
Multiple backend entrypoints

Members:
`ui-server.ts`, `ui-server-refactored.ts`, `src/server/*`, `src/routes/*`

What overlaps:
Two overlapping server architectures (legacy monolith + modular refactor).

Which appears strongest:
`ui-server.ts` currently strongest operational entry (script wiring).

Which appears historical/noisy:
Partial migration artifacts and overlapping route implementations.

Safe consolidation recommendation:
Choose one canonical server path and explicitly route all scripts/tests/docs to it.

Unsafe conflations to avoid:
Do not assume both entrypoints are behaviorally identical.

## Cluster 3
Cluster:
Completion/final/status authority inflation in docs

Members:
Root/docs/meta-log documents with `COMPLETE`, `FINAL`, `STATUS`, `SUMMARY`, `READY` naming.

What overlaps:
Multiple claims of completion across different phases and subsystems without one implementation gate.

Which appears strongest:
Implementation files + runnable scripts + test gates.

Which appears historical/noisy:
Status narratives and milestone summaries disconnected from current runnable state.

Safe consolidation recommendation:
Demote milestone docs to historical log; add explicit “verified by” gate references.

Unsafe conflations to avoid:
Do not use “COMPLETE/FINAL” filenames as production truth evidence.

## Cluster 4
Cluster:
Committed test/report artifacts

Members:
`playwright-report/`, `test-results/`, `ui/coverage/`, logs and screenshots/videos under test outputs.

What overlaps:
Transient run outputs overlap with real tests and can imply recent green status.

Which appears strongest:
Test source in `tests/*` and executable test commands.

Which appears historical/noisy:
Committed run artifacts from prior executions.

Safe consolidation recommendation:
Exclude transient artifacts from canonical repo surfaces.

Unsafe conflations to avoid:
Do not infer current pass/fail from stale report directories.

## Cluster 5
Cluster:
Embedded sibling repos/subprojects

Members:
`meta-log/`, `meta-log-db/`, `speak-generate-templates/`, `template-projector/`

What overlaps:
Own package/docs/tests/build stacks embedded inside automaton workspace.

Which appears strongest:
Each should be treated as independent project roots.

Which appears historical/noisy:
Cross-embedded node_modules, dist, and status docs inside parent repo context.

Safe consolidation recommendation:
Index as sibling systems; document explicit integration contracts only.

Unsafe conflations to avoid:
Do not treat embedded repos as a single coherent automaton runtime.

## Cluster 6
Cluster:
Generated/variant JSONL and CanvasL proliferation

Members:
`automaton.fast.canvasl`, `automaton.native.canvasl`, `automaton.gpt-oss:20b.canvasl`, `automaton.llama3.2:latest.canvasl`, `automaton.metaverse.canvasl`, `generate.metaverse.jsonl`, `examples/*.canvasl`, `examples/*.canvasl.txt`

What overlaps:
Semantically similar but variant/generated artifacts with unclear canonical ordering.

Which appears strongest:
`automaton.jsonl`, `automaton-kernel.seed.jsonl`, `automaton-kernel.jsonl`.

Which appears historical/noisy:
Model-tagged variants and mirrored `.txt` duplicates.

Safe consolidation recommendation:
Tag canonical vs generated variant lineage; move generated variants to fixture/artifact folders.

Unsafe conflations to avoid:
Do not merge all variants as if equivalent runtime truth.

## Cluster 7
Cluster:
Deployment pathway overlap

Members:
`docker-compose*.yml`, `deploy.sh`, `deploy-k8s.sh`, `deploy-pm2.sh`, `k8s/*`, `ecosystem.config.js`

What overlaps:
Competing deployment contracts with inconsistent ports/env conventions and assumptions.

Which appears strongest:
No single path is clearly canonical today.

Which appears historical/noisy:
Parallel deployment scripts and legacy examples with conflicting defaults.

Safe consolidation recommendation:
Declare one production path + one local dev path; mark others archived.

Unsafe conflations to avoid:
Do not assume successful commands in one path validate all others.

## Cluster 8
Cluster:
Kernel/runtime/projection semantic overlap

Members:
`evolutions/advanced-automaton/*`, root JSONL artifacts, `ui/*metaverse*`, `UNIFIED_UI_ARCHITECTURE.md`

What overlaps:
Kernel mutation logic, runtime orchestration, and projection concerns intermixed in one repo narrative.

Which appears strongest:
Advanced automaton runtime for mutable state execution.

Which appears historical/noisy:
Umbrella metaverse framing that collapses adapter/runtime distinctions.

Safe consolidation recommendation:
Separate kernel package, runtime package, and projection package contracts.

Unsafe conflations to avoid:
Do not make UI/projection authority by accidental coupling.
