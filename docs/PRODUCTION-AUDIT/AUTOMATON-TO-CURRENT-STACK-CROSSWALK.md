# AUTOMATON To Current Stack Crosswalk

Automaton surface | Closest current sibling | Relationship | Keep / Mine / Ignore | Notes
---|---|---|---|---
`evolutions/advanced-automaton/advanced-automaton.ts` | `metaverse-kit` | Early runtime/state-engine ancestor with mutable JSONL looping | Mine | Useful as historical runtime behavior reference; lacks strict authority/determinism discipline.
`scripts/golden-replay.sh` + `scripts/append-to-port-matroid.sh` | `port-matroid` | Direct producer -> replay-hash bridge | Keep | Concrete deterministic cross-repo linkage already operational.
`automaton-kernel.seed.jsonl` + `automaton-kernel.jsonl` | `modem-canvas` | Declarative artifact lineage and canvas substrate concepts | Mine | Good extraction candidate for seed/kernel artifact semantics.
`automaton.jsonl` mutable operational ledger | `psync` | Predecessor pattern for append/mutate state flow [inferred] | Mine | Useful for genealogy; not directly reusable as deterministic protocol artifact.
`ui/` projection shell and portal tabs | `metaverse-build` | Ancestor for projection/runtime orchestration surfaces [inferred] | Mine | Keep as projection UX lineage, not as authority kernel.
`ui/src/components/Bundle/*` | `metaverse-kit` | Transitional projection for bundle/receipt narratives [inferred] | Mine | Signals migration toward bundle/receipt discipline.
`r5rs-canvas-engine.scm` + R5RS-linked JSONL metadata | `ulp-core-invariant` | Conceptual bridge for declarative/invariant framing [inferred] | Mine | Rich idea source; integration here is partial.
`meta-log/` embedded repo | `mind-git` | Knowledge/provenance/federation adjacency [inferred] | Mine | Treat as separate sibling history, not integrated automaton kernel.
`meta-log-db/` embedded repo | `waveform-core` | Engine-level logic/validation substrate adjacency [inferred] | Mine | Independent DB/logic system with its own lifecycle.
`template-projector/` | `metaverse-build` | Projection/template tooling parallel track | Mine | Candidate for separate projection tool index.
`speak-generate-templates/` | `mnemonic-web-app` | Voice/template interaction surface adjacency [inferred] | Mine | Separate app domain; do not fold into kernel runtime.
`src/auth/*` + identity/session routes | `autonomous-identity` | Identity/auth feature lineage | Mine | Extract auth contract ideas, not full coupling.
`docs/13-Federated-Provenance-Meta-Log` + dedup docs | `boundary-interior-combinatorial-framework` | Boundary/provenance law narrative ancestor [inferred] | Mine | Conceptually important, enforcement partial in automaton.
`docs` completion/final/status clusters | `metaverse-kit` | Governance contrast signal | Ignore | Useful only as historical notes; high overclaim risk.
`k8s/`, `docker-compose*`, `deploy*.sh` proliferation | `metaverse-build` | Infrastructure experimentation ancestor | Mine | Keep patterns, but do not revive as-is.
`VirtualWorld`/`Metaverse*` UI renderers | `metaverse-build` | Projection stack experimentation | Mine | Good visual/interaction prototypes, not protocol authority.
`knowledge-base*.jsonl` + NL query evolutions | `psync` | Data/agent query experiment lineage [inferred] | Mine | Preserve for artifact mining and eval corpora.
`benchmark-results-ulp*.jsonl` | `ulp-core-invariant` | Performance/comparison historical artifacts | Ignore | Keep externally if needed, not canonical runtime signal.
`AGENTS.md`-driven agent scaffolding in service layer | `metaverse-kit` | Early agent interface conventions | Mine | Mostly static defaults/placeholders; needs stricter contracts.
