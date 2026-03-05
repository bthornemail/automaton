# Portal Contract (Fail-Closed)

Status: authoritative for portal bundle load/verify behavior.

## Canonical Rule
- NDJSON is canonical.
- Portal artifacts are projections and must be treated as data-only.
- Portal must never execute untrusted bundle content.

## Required Bundle Files
The portal loader must require these files at bundle root:

- `index.json`
- `build-replay-manifest.json`
- `build-replay-check.json`
- `build-replay.html`
- `build-replay.svg`
- `build-replay.ndjson`
- `build-replay.canvas.json`
- `build-replay.canvasl`
- `build-replay.canvasl.summary.json`

## Optional Evidence Files
These may exist and can be surfaced in UI, but are not required:

- `probe.json`
- `catalog.json`
- `position.json`
- `logs/**`

## Optional Bridge Attachments
When provided, these files become verified projection attachments and must be checked:

- `portal-scene.json`
- `portal-bridge.check.json`

Gate invocation must pass explicit relative paths:
- `--portal-scene <path>`
- `--portal-bridge-check <path>`

## Verification Rules (MUST)
1. Loader must reject bundles missing any required file.
2. Loader must validate digest entries from `build-replay-manifest.json` when available.
3. Loader must enforce path sandbox:
   - reject absolute paths in manifest/index references,
   - reject any path with `..` traversal segments.
4. Loader must only show `Verified` badge if required checks pass.
5. Loader must not read files outside bundle root.
6. If bridge attachments are provided:
   - `portal-bridge.check.json.pass` must be `true`,
   - `portal-bridge.check.json.outputs["portal-scene.json"].sha256` must match `portal-scene.json`,
   - `portal-scene.json.inputs.ndjson.sha256` must match `build-replay.ndjson` digest from manifest when available,
   - `portal-scene.json.inputs.svg.sha256` must match `build-replay.svg` digest from manifest when available,
   - avatar source paths in `portal-scene.json` must pass path sandbox rules.

## Portal Gate Artifacts
`portal-gate` command must emit:

- `portal-gate.json`
- `portal-gate.ndjson`

Both artifacts are projection evidence and must be deterministic in schema/order.

## Non-Goals
- Canon rewrite or mutation
- Runtime code execution from bundle payloads
- Implicit remote fetch as part of verification
