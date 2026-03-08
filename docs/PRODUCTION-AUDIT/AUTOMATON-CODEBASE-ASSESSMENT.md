# AUTOMATON Codebase Assessment

### 1. Repository purpose (implementation-grounded)
`automaton` is a mixed repository whose strongest implemented center is a TypeScript automaton runtime (`evolutions/advanced-automaton/advanced-automaton.ts`) wrapped by Express/WebSocket API servers (`ui-server.ts`, `src/server/*`) and a React UI (`ui/`). It also stores large JSONL/CanvasL artifact sets used as runtime data and projection inputs. It is not a single clean kernel or single deployable platform; it is not one coherent metaverse runtime with one authority surface, and it is not a deterministic protocol-grade stack in its current operational behavior.

### 2. Current production reading
- Runnable:
  - Backend server path via `ui-server.ts` and modular `src/server/index.ts` is runnable.
  - UI app in `ui/` is runnable.
  - Core automaton loop implementations in `evolutions/*` are runnable scripts.
  - Minimal deterministic replay script exists (`scripts/golden-replay.sh`) but is scoped to a producer bridge fixture.
- Core:
  - Real kernel behavior is mostly in `evolutions/advanced-automaton/advanced-automaton.ts` plus the JSONL files it mutates (`automaton.jsonl`, `automaton-kernel*.jsonl`).
- UI/projection:
  - UI is broad, multi-surface projection/editor/orchestration with many visualization layers and service abstractions.
- Generated:
  - `dist/`, `ui/dist/`, `playwright-report/`, `test-results/`, many benchmark/log artifacts, and large generated JSONL/CanvasL variants.
- Duplicated:
  - `ui-server.ts` and modular `src/server/*` overlap.
  - Repeated “complete/final/status” docs across root/docs/meta-log subtree.
  - `.canvasl` and `.canvasl.txt` pairs in `examples/`.
  - Variant automaton files (`automaton.fast.canvasl`, `automaton.native.canvasl`, model-specific variants).
- Experimental:
  - Self-modification/memory spawner scripts and several metaverse service layers are partially demonstrative.
- Likely obsolete/noisy:
  - Committed reports/log bundles and stale deployment variants with inconsistent ports/files.
  - Embedded sibling repos (`meta-log`, `meta-log-db`, `speak-generate-templates`) treated as if part of one runtime.

### 3. Top-level subsystem inventory
Subsystem | Path | Type | Actual status | Canonical role | Evidence
---|---|---|---|---|---
Advanced automaton runtime | `evolutions/advanced-automaton/advanced-automaton.ts` | kernel | active | Stateful execution + JSONL load/save/dedup/self-modification | Class instantiated by `ui-server.ts` and `src/server/index.ts`
Continuous runner | `evolutions/continuous-automaton/continuous-automaton.ts` | runtime | active | Interval runner/action policy | Used by `scripts/run-automaton.sh`
Ollama runner | `evolutions/ollama-automaton/ollama-automaton.ts` | runtime | active | LLM-driven action selection | Script-wired and model routing logic present
Legacy main parser | `main.ts` | experiment | prototype | Grok markdown JSONL extractor/parser | Independent parser not wired to server runtime
Primary server | `ui-server.ts` | runtime | active | HTTP/API + static UI + WS + legacy API multiplexer | `package.json` `dev` script targets this file
Refactored server entry | `ui-server-refactored.ts` + `src/server/*` | runtime | partial | Modularized server architecture | Exists and starts `src/server`, overlaps `ui-server.ts`
API routes | `src/routes/*` | runtime | partial | Auth/agent/NL query API surfaces | Some routes fully implemented, some placeholders
React UI app | `ui/` | ui | active | Main interaction/projection shell | Vite app with many components/services
Metaverse 3D/portal components | `ui/src/components/*Metaverse*`, `*VirtualWorld*`, `AIPortal` | projection | partial | Visualization/editor/portal surfaces | Rich UI code; backend contract not uniformly strict
Canvas parsing/editing services | `ui/src/services/jsonl-canvas-service.ts`, `canvasl-3d-service.ts` | projection | active | JSONL parsing + 2D/3D view model | Used by metaverse render components
CanvasL language support | `ui/src/extensions/canvasl-language.ts`, `ui/src/grammars/*` | language | active | Editor syntax support | CodeMirror extensions + grammar files present
R5RS engine source | `r5rs-canvas-engine.scm` | language | partial | Scheme function corpus + conceptual function registry | Large Scheme file; no direct in-process evaluator wiring in backend
JSONL extraction tools | `extract.jsonl.ts`, `parsed.jsonl.ts` | bridge | active | Markdown-to-JSONL extraction tooling | Scripted extract/parse from `grok_files`
CanvasL validator | `validate-canvasl.ts` | testing | active | Structural validation for canvasl files | Standalone validation script
Seed/kernel artifacts | `automaton-kernel.seed.jsonl`, `automaton-kernel.jsonl` | schema | active | Bootstrap and expanded automaton representations | Loaded/referenced across runtime and UI
Operational automaton artifact | `automaton.jsonl` | runtime | active | Mutable operational state ledger | Loaded by default in runtime
Metaverse generator artifact | `generate.metaverse.jsonl` | metaverse | generated | Projection graph describing references/topologies | Content pattern aligns with `opencode-bridge.ts` emitter
Meta-log embedded repo | `meta-log/` | provenance | duplicate | External provenance/federation system vendored in | Own `.git`, own docs/tests/builds
Meta-log-db embedded repo | `meta-log-db/` | provenance | duplicate | External DB/logic engine vendored in | Own `.git`, own package/tests/src
Template projector subproject | `template-projector/` | projection | duplicate | Separate projector package/artifacts | Own package + dist + reports
Speak-generate-templates subproject | `speak-generate-templates/` | plugin | duplicate | Separate template/voice app | Own `.git`, package, docs
Deployment stack variants | `docker-compose*.yml`, `k8s/*`, `deploy*.sh`, `ecosystem.config.js` | deployment | partial | Multiple deployment stories | Port/env/path inconsistencies across files
Golden replay bridge | `scripts/golden-replay.sh`, `golden/ulp-producer/*` | testing | active | Deterministic replay hash check via `port-matroid` | Concrete script + committed golden hash
Test suites | `tests/unit`, `tests/e2e`, `src/__tests__` | testing | partial | Intended regression coverage | Current Jest toolchain mismatch prevents unit run
Generated build output | `dist/`, `ui/dist/` | generated | generated | Build outputs | Compiled JS, sourcemaps, bundled assets
Test artifacts | `playwright-report/`, `test-results/` | generated | generated | Test output snapshots/videos/reports | Committed transient artifacts

### 4. Core architecture reconstruction
Most plausible kernel reading:
- Kernel state machine + mutation logic: `evolutions/advanced-automaton/advanced-automaton.ts`.
- Default mutable substrate: `automaton.jsonl` (loaded, deduped, mutated, saved).
- Canonical-ish bootstrap artifacts: `automaton-kernel.seed.jsonl` -> `automaton-kernel.jsonl` (as designed intent).

Orchestration layers:
- Runtime loops and policy: `evolutions/continuous-automaton/continuous-automaton.ts`, `evolutions/ollama-automaton/ollama-automaton.ts`, `scripts/run-automaton.sh`.
- Server orchestration: `ui-server.ts` (legacy monolith) and `src/server/*` (modular partial replacement).

Projection/view layers:
- `ui/` (React views, editors, metaverse renderers, portal/agent experiences).
- JSONL/CanvasL loaders and graph builders in UI service layer.

Important caveat: runtime action selection and timestamps use nondeterministic sources (`Math.random()`, `Date.now()`), so replay-deterministic kernel behavior is not currently guaranteed.

### 5. Metaverse/UI architecture reconstruction
What metaverse parts were trying to do:
- Treat JSONL/CanvasL files as shared graph substrate for 2D canvas + 3D “metaverse” views.
- Build multiple interchangeable frontends (portal chat, virtual world, avatar customization, 3D topology graphs).
- Use `generate.metaverse.jsonl` as a unifying reference graph for kernel/seed/canvas-space/automaton relationships.

Investigated surfaces:
- `ui/`: extensive implementation of renderers/services (`MetaverseCanvas3D`, `GrokMetaverseRenderer`, `UnifiedMetaverseView`, portal services).
- Docs in `docs/03`, `docs/18`, `docs/20`, `docs/21`: many completion/status claims.
- `template-projector/`, `speak-generate-templates/`: separate subprojects with their own build systems.
- `automaton.metaverse.canvasl`, `generate.metaverse.jsonl`: large graph artifacts that look generated/composed.
- `UNIFIED_UI_ARCHITECTURE.md`: claims broad unification and migration.

Assessment:
- UI was intended to render layered projections from JSONL/CanvasL plus avatar/world interactions.
- Data source pipeline is partly real (`/api/jsonl/*`, UI loaders, parsing services), but semantics vary per component and many components are optional/parallel.
- GLB/SVG/templates:
  - SVG surfaces are concretely implemented in `AvatarComposer`.
  - GLTF/3D features are implemented as rendering components, but not a single authoritative runtime contract.
  - Templates are partly separate app domains (`template-projector`, `speak-generate-templates`).
- Overall: mostly projection shell plus multiple experiments, not one cohesive metaverse authority/runtime kernel.

### 6. JSONL / CanvasL / R5RS assessment
Audited files:
- `r5rs-canvas-engine.scm`
- `extract.jsonl.ts`
- `parsed.jsonl.ts`
- `validate-canvasl.ts`
- `examples/*.canvasl`
- `automaton-kernel.seed.jsonl`
- `automaton-kernel.jsonl`

Findings:
- CanvasL is real as a format/editing/validation surface in this repo.
- JSONL is the primary operational substrate for runtime state and for many UI/data services.
- R5RS integration is mostly declarative/reference-driven:
  - Scheme corpus is large and function-rich.
  - JSONL artifacts reference `r5rs:*` functions in metadata.
  - Direct execution coupling from backend runtime to Scheme evaluator is limited or indirect [inferred].
- Stable declarative execution model:
  - Partially present as design pattern (seed/kernel/metadata regeneration narratives).
  - Not fully enforced end-to-end in runtime with fail-closed deterministic semantics.

### 7. Provenance / meta-log / knowledge system assessment
Audited:
- `meta-log/`
- `meta-log-db/`
- provenance docs and dedup docs
- snapshot/memory tools
- knowledge base files (`knowledge-base*.jsonl`)

Findings:
- Provenance is partly implemented inside `advanced-automaton.ts` (provenance-aware dedup/history handling).
- Strong provenance language also exists in docs, but enforcement is uneven outside that runtime path.
- `meta-log` and `meta-log-db` are embedded sibling systems, not cleanly integrated as one in-process kernel.
- Dedup/provenance logic aimed to preserve same-ID lineage and cross-file history, but broader repo behavior still includes noisy regenerated artifacts and mutable logs that dilute provenance guarantees.

Conclusion:
- Provenance is a real feature in some paths, but overall repository-level provenance law is auxiliary/partial rather than globally enforced kernel law.

### 8. Evolution / self-modification / learning assessment
Audited:
- `evolutions/`
- `automaton-memory-spawner.ts`
- `integrate-learning-system.ts`
- `self-modification-demo.ts`
- snapshot/memory tools
- learning docs

Classification:
- `advanced-automaton` self-modification: implemented.
- Continuous/Ollama runners: implemented.
- Learning integration script: partial (workflow stubs, some steps delegated/manual).
- Memory spawner: simulation/demo leaning prototype (aggressive polling, child-script generation, orchestration risk).
- Snapshot analysis tooling: implemented scripts, experimental usage quality.
- Several evolution subfolders: historical experiment/prototype mix.

Net:
- Evolution/self-modification exists in executable form, but learning/self-optimization ecosystem is heterogeneous and partly demonstrative.

### 9. Deployment / infra assessment
Audited:
- Docker + compose variants
- K8s manifests and scripts
- PM2 config
- monitoring stack

Findings:
- Deployability exists, but as multiple overlapping paths.
- No single clearly canonical deployment path.
- Inconsistencies observed:
  - Different ports across scripts/config/docs.
  - Compose file references files not present under expected names in places.
  - Startup scripts and printed URLs differ from server defaults.

Conclusion:
- Many partially overlapping deployment systems, not one clean authoritative deployment architecture.

### 10. Duplication / generated noise / false authority
Explicitly identified:
- Generated dist vs source:
  - `dist/`, `ui/dist/` committed alongside source.
- Duplicate app/server paths:
  - `ui-server.ts` versus `ui-server-refactored.ts` + `src/server/*`.
- Repeated completion/final docs:
  - Large set of `COMPLETE`, `FINAL`, `STATUS`, `SUMMARY` docs in root/docs/meta-log.
- Committed logs/reports/build outputs:
  - `playwright-report/`, `test-results/`, `logs/`, benchmark outputs.
- Vendored/embedded subprojects:
  - `meta-log/`, `meta-log-db/`, `template-projector/`, `speak-generate-templates/`.
- Generated JSONL/CanvasL variants:
  - Model/variant-specific automaton files and duplicated `.txt` mirrors.

Danger conditions present:
- docs overclaiming beyond code
- UI/projection mistaken for kernel
- generated dist mistaken for source truth
- embedded sibling repos mistaken for one coherent runtime
- “metaverse” used as umbrella for unrelated subsystems
- test artifacts/reports producing false confidence
- multiple unfinished/overlapping deployment systems

### 11. Canonization summary
What this repository canonizes:
A TypeScript automaton runtime over JSONL state with practical server/UI wrappers, plus a real but uneven JSONL/CanvasL tooling surface.

What this repository experiments with:
Metaverse portal compositions, multi-agent orchestration, self-modification/learning scripts, R5RS-linked declarative regeneration narratives, and multiple deployment topologies.

What this repository projects/renders:
2D/3D/portal visualizations, avatar/template/world editors, chat/agent dashboards, and JSONL/CanvasL-derived graph views.

What this repository must not be mistaken for:
A single deterministic authority kernel with one canonical runtime/deploy path and uniformly enforced protocol invariants.

### 12. Recommendation
Strongest core surface:
`evolutions/advanced-automaton/advanced-automaton.ts` + `automaton.jsonl`/`automaton-kernel*.jsonl`.

Strongest metaverse/projection surface:
`ui/` (especially JSONL/Canvas services + selected metaverse renderers), treated as projection layer.

Strongest provenance-related surface:
Provenance-aware dedup/history in `advanced-automaton.ts` plus `DEDUPLICATION_PROVENANCE_EVALUATION.md` lineage.

Strongest declarative/runtime surface:
JSONL/CanvasL artifact + parser/validator/tool chain (`validate-canvasl.ts`, `extract.jsonl.ts`, UI JSONL loaders), with R5RS metadata references.

Largest architectural confusion:
Kernel/runtime/projection/deployment and embedded sibling repos are co-located without clear authority boundaries.

Highest-value cleanup target:
Server/runtime authority path unification (`ui-server.ts` vs `src/server/*`) and removal/quarantine of generated/test-output noise.

Highest-value extraction candidate:
Extract minimal automaton kernel package: advanced runtime + canonical JSONL schemas + deterministic replay harness.

Best way to index this repo in the workspace spine:
As a constitutional ancestor for JSONL/CanvasL + projection experiments, with strict tags separating `kernel ancestor`, `projection shell`, and `embedded sibling experiments`.

Production truth today:
Mixed runtime + projection monorepo with partial coherence and high artifact noise.
Best kernel reading:
Advanced TS automaton class over mutable JSONL state.
Best metaverse reading:
Multi-view projection shell over JSONL/CanvasL, not authority runtime.
Best declarative/runtime reading:
JSONL primary substrate; CanvasL/editor grammar real; R5RS mostly referenced/declarative.
Best provenance reading:
Local dedup/provenance mechanisms exist, but global provenance law is not uniformly enforced.
Most misleading surface:
Completion/final/status documentation clusters implying singular production completeness.
Most salvageable surface:
Core automaton runtime + JSONL tooling + selected UI projection primitives.
Most important extraction candidate:
Deterministic kernel package with strict schema+replay gates, decoupled from portal/UI and embedded repos.
Most important documentation correction:
Explicitly separate authoritative runtime state from projection/UI artifacts and from vendored sibling systems.
