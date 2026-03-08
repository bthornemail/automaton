# AUTOMATON Metaverse Reading

## A. Evidence for metaverse runtime
- Backend serves JSONL files and metaverse-related APIs through `ui-server.ts` legacy API handler (`/api/jsonl/*` and related routes).
- UI contains concrete 3D render/runtime code (`ui/src/components/MetaverseCanvas3D/*`, `GrokMetaverseRenderer`, `UnifiedMetaverseView`, `VirtualWorld/*`).
- Services parse and map JSONL into graph/runtime structures (`ui/src/services/jsonl-canvas-service.ts`, `grok-metaverse-service.ts`, `metaverse-portal-service.ts`).
- Continuous automaton runtime can mutate `automaton.jsonl`, and UI reads the same files.

## B. Evidence for metaverse projection/view shell
- Most metaverse components are rendering-focused and state-projection-focused, not authority state kernels.
- `generate.metaverse.jsonl` content appears emitter/composition-driven from `opencode-bridge.ts`, functioning as projection topology and reference map.
- `UNIFIED_UI_ARCHITECTURE.md` emphasizes unified UI state/API/event architecture, not canonical protocol authority.
- Multiple optional view systems coexist (portal chat, world view, 3D graph, avatar composer), indicating shell composition rather than single runtime model.

## C. Data sources (JSONL/CanvasL/templates/knowledge base)
- Primary source files in repo root and `ui/dist/jsonl`: `automaton.jsonl`, `automaton-kernel.jsonl`, `automaton-kernel.seed.jsonl`, `automaton.canvas.space.jsonl`, `generate.metaverse.jsonl`, `r5rs-functions-trie.jsonl`.
- CanvasL examples/variants in root and `examples/`.
- Knowledge source files: `knowledge-base.jsonl`, `knowledge-base-test.jsonl`, plus extraction flow in `evolutions/document-knowledge-extractor/*`.
- Template/projector sources exist as adjacent embedded projects (`template-projector`, `speak-generate-templates`).

## D. Rendering/projection formats (GLB/SVG/templates/portal/UI)
- SVG: concretely implemented in `AvatarComposer` export/signature flow.
- GLTF/3D: implemented as Three.js render layers/components; practical rendering code exists.
- Templates: implemented in separate subprojects and partially referenced by main UI ecosystem.
- Portal/UI: substantial tabbed UI and service graph for chat/agent/world interactions.

Assessment: these formats behave as projection adapters and authoring surfaces; they are not shown as one authoritative world-state engine.

## E. Agent/portal behavior
- Agent API is implemented (`src/routes/agent-api.ts`) but backend `AgentService` uses mostly default/static agent definitions and placeholder handlers for some operations.
- AI portal UI behavior is substantial, but many flows are UI/service-level orchestration with soft contracts.
- OpenCode/Ollama integrations are present and runnable but best treated as adaptive control plugins, not deterministic canonical protocol engines.

## F. What was actually working
- Serving and viewing JSONL-backed data in UI.
- Running automaton loops and mutating runtime JSONL.
- Rendering 2D/3D projections and interactive portal surfaces.
- Basic API/auth/rate-limit server plumbing.
- Determinism-relevant golden replay check exists for `ulp` producer bridge script (`scripts/golden-replay.sh`).

## G. What was mostly aspirational
- A single coherent “metaverse runtime” with strict authority boundaries and deterministic closure across all subsystems.
- Full enforcement of R5RS-driven regeneration as executable canonical path.
- Unified deployment architecture despite multiple overlapping stacks.
- “Complete/final/production-ready” claims across many docs where implementation coherence is partial.

## H. How this relates to later repos (`metaverse-kit`, `metaverse-build`, `psync`, etc.) `[inferred]`
- `metaverse-kit`: appears to formalize authority/protocol fail-closed discipline that this repo explores but does not fully enforce.
- `metaverse-build`: likely absorbs deployment/runtime boundary hardening that is fragmented here.
- `psync`: likely successor for deterministic synchronization semantics vs ad hoc mutable JSONL operations here.
- `port-matroid`: directly linked via scripts and golden replay hashing; this is a concrete bridge from automaton artifacts into deterministic replay tooling.
- Overall lineage [inferred]: `automaton` acts as a high-variance ancestor/prototyping basin for later deterministic, boundary-governed repos.
