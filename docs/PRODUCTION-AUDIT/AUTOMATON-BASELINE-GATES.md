# AUTOMATON Baseline Gates (Phase 0)

Generated (UTC): 2026-03-07T12:44:35Z
Commit: c509f0513447d8ac7f6c5681e0ddfaba6296a63a
Manifest:
- `docs/PRODUCTION-AUDIT/AUTOMATON-FROZEN-MANIFEST.sha256`
- scope: git-tracked-regular-files

## Gate Results
1. Command: `npm run -s type-check`
- Exit code: 0
- Result: PASS
- Log: `docs/PRODUCTION-AUDIT/_phase0-type-check.log`

2. Command: `npm run -s test:unit -- tests/unit/server/automaton-controller.test.ts --runInBand`
- Exit code: 1
- Result: FAIL
- Log: `docs/PRODUCTION-AUDIT/_phase0-test-unit.log`
- First failing block:

```
ts-jest[versions] (WARN) Version 30.2.0 of jest installed has not been tested with ts-jest. If you're experiencing issues, consider using a supported version (>=27.0.0 <28.0.0-0). Please do not report issues in ts-jest if you are using unsupported versions.
ts-jest[versions] (WARN) Version 5.9.3 of typescript installed has not been tested with ts-jest. If you're experiencing issues, consider using a supported version (>=3.8.0 <5.0.0-0). Please do not report issues in ts-jest if you are using unsupported versions.
FAIL tests/unit/server/automaton-controller.test.ts
  ● Test suite failed to run

    ● Invalid return value:
      `process()` or/and `processAsync()` method of code transformer found at
      "/home/main/devops/automaton/node_modules/ts-jest/dist/index.js"
      should return an object or a Promise resolving to an object. The object
      must have `code` property with a string of processed code.
      This error may be caused by a breaking change in Jest 28:
      https://jest-archive-august-2023.netlify.app/docs/28.x/upgrading-to-jest28#transformer
      Code Transformation Documentation:
      https://jestjs.io/docs/code-transformation

      at ScriptTransformer._buildTransformResult (node_modules/@jest/transform/build/index.js:340:15)
      at ScriptTransformer.transformSource (node_modules/@jest/transform/build/index.js:431:17)
      at ScriptTransformer._transformAndBuildScript (node_modules/@jest/transform/build/index.js:519:40)
      at ScriptTransformer.transform (node_modules/@jest/transform/build/index.js:558:19)

```

## Baseline Interpretation
- TypeScript compilation/type graph is currently valid for the checked scope.
- Unit tests are currently blocked by tooling incompatibility in this repository baseline:
  - `jest@30.x` paired with `ts-jest@29.x`
  - transformer failure: "Invalid return value ... code transformer ... should return an object with code property"
- This failure is pre-existing baseline behavior for Phase 0 freeze and must not be masked.
