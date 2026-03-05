#!/usr/bin/env node
import fs from 'node:fs';
import path from 'node:path';
import crypto from 'node:crypto';

function parseArgs(argv) {
  const out = {};
  for (let i = 2; i < argv.length; i += 1) {
    const arg = argv[i];
    if (!arg.startsWith('--')) continue;
    const key = arg.slice(2);
    const val = argv[i + 1] && !argv[i + 1].startsWith('--') ? argv[++i] : true;
    out[key] = val;
  }
  return out;
}

function sha256File(filePath) {
  return `sha256:${crypto.createHash('sha256').update(fs.readFileSync(filePath)).digest('hex')}`;
}

function isUnsafeRelativePath(p) {
  if (typeof p !== 'string' || !p) return true;
  if (path.isAbsolute(p)) return true;
  const norm = path.posix.normalize(p.replace(/\\/g, '/'));
  return norm.startsWith('../') || norm.includes('/../') || norm === '..';
}

function safeJsonRead(filePath) {
  return JSON.parse(fs.readFileSync(filePath, 'utf8'));
}

function digestForManifestPath(manifest, relPath) {
  if (!manifest || typeof manifest.outputs !== 'object' || manifest.outputs === null) return null;
  const direct = manifest.outputs[relPath] || null;
  if (direct && typeof direct.sha256 === 'string') return direct.sha256;
  const byPath = Object.values(manifest.outputs).find((v) => v && v.path === relPath);
  if (byPath && typeof byPath.sha256 === 'string') return byPath.sha256;
  return null;
}

function main() {
  const args = parseArgs(process.argv);
  const bundleDir = path.resolve(String(args.bundle || '.'));
  const outDir = path.resolve(String(args.out || bundleDir));
  fs.mkdirSync(outDir, { recursive: true });

  const required = [
    'index.json',
    'build-replay-manifest.json',
    'build-replay-check.json',
    'build-replay.html',
    'build-replay.svg',
    'build-replay.ndjson',
    'build-replay.canvas.json',
    'build-replay.canvasl',
    'build-replay.canvasl.summary.json'
  ];

  const events = [];
  const failures = [];
  let seq = 1;

  function emit(event, payload) {
    events.push({ seq: seq++, event, payload });
  }

  emit('portal.gate.start', { bundle_dir: bundleDir, out_dir: outDir });

  const fileChecks = required.map((rel) => {
    const abs = path.join(bundleDir, rel);
    const exists = fs.existsSync(abs) && fs.statSync(abs).isFile();
    if (!exists) failures.push(`missing required file: ${rel}`);
    emit('portal.gate.file', { path: rel, exists });
    return { rel, abs, exists };
  });

  let manifest = null;
  let indexJson = null;
  let bridgeScene = null;
  let bridgeCheck = null;

  const manifestPath = path.join(bundleDir, 'build-replay-manifest.json');
  const indexPath = path.join(bundleDir, 'index.json');

  if (fs.existsSync(manifestPath)) {
    try {
      manifest = safeJsonRead(manifestPath);
      emit('portal.gate.manifest.read', { ok: true });
    } catch (err) {
      failures.push(`invalid manifest json: ${String(err.message || err)}`);
      emit('portal.gate.manifest.read', { ok: false });
    }
  }

  if (fs.existsSync(indexPath)) {
    try {
      indexJson = safeJsonRead(indexPath);
      emit('portal.gate.index.read', { ok: true });
    } catch (err) {
      failures.push(`invalid index json: ${String(err.message || err)}`);
      emit('portal.gate.index.read', { ok: false });
    }
  }

  if (manifest && typeof manifest.outputs === 'object' && manifest.outputs !== null) {
    const entries = Object.entries(manifest.outputs);
    for (const [name, meta] of entries) {
      const relPath = meta && typeof meta.path === 'string' ? meta.path : name;
      if (isUnsafeRelativePath(relPath)) {
        failures.push(`unsafe manifest path: ${name} -> ${relPath}`);
        emit('portal.gate.path.unsafe', { source: 'manifest', key: name, path: relPath });
      } else {
        emit('portal.gate.path.safe', { source: 'manifest', key: name, path: relPath });
      }
    }
  }

  if (indexJson && typeof indexJson.artifacts === 'object' && indexJson.artifacts !== null) {
    for (const [key, meta] of Object.entries(indexJson.artifacts)) {
      const relPath = meta && typeof meta.path === 'string' ? meta.path : null;
      if (!relPath) continue;
      if (isUnsafeRelativePath(relPath)) {
        failures.push(`unsafe index path: ${key} -> ${relPath}`);
        emit('portal.gate.path.unsafe', { source: 'index', key, path: relPath });
      } else {
        emit('portal.gate.path.safe', { source: 'index', key, path: relPath });
      }
    }
  }

  // Optional projection attachments from external bridge.
  const portalSceneRel = args['portal-scene'] || null;
  const portalBridgeCheckRel = args['portal-bridge-check'] || null;
  const optionalBridgeAttached = Boolean(portalSceneRel || portalBridgeCheckRel);
  if (portalSceneRel && !portalBridgeCheckRel) {
    failures.push('portal bridge attachment incomplete: missing --portal-bridge-check');
  }
  if (!portalSceneRel && portalBridgeCheckRel) {
    failures.push('portal bridge attachment incomplete: missing --portal-scene');
  }

  let portalSceneAbs = null;
  let portalBridgeCheckAbs = null;
  if (optionalBridgeAttached && portalSceneRel && portalBridgeCheckRel) {
    if (isUnsafeRelativePath(portalSceneRel)) {
      failures.push(`unsafe portal scene path: ${portalSceneRel}`);
    }
    if (isUnsafeRelativePath(portalBridgeCheckRel)) {
      failures.push(`unsafe portal bridge check path: ${portalBridgeCheckRel}`);
    }

    portalSceneAbs = path.join(bundleDir, portalSceneRel);
    portalBridgeCheckAbs = path.join(bundleDir, portalBridgeCheckRel);

    if (!fs.existsSync(portalSceneAbs)) {
      failures.push(`missing portal scene file: ${portalSceneRel}`);
    }
    if (!fs.existsSync(portalBridgeCheckAbs)) {
      failures.push(`missing portal bridge check file: ${portalBridgeCheckRel}`);
    }

    if (fs.existsSync(portalSceneAbs)) {
      try {
        bridgeScene = safeJsonRead(portalSceneAbs);
        emit('portal.gate.bridge.scene.read', { ok: true, path: portalSceneRel });
      } catch (err) {
        failures.push(`invalid portal scene json: ${String(err.message || err)}`);
        emit('portal.gate.bridge.scene.read', { ok: false, path: portalSceneRel });
      }
    }
    if (fs.existsSync(portalBridgeCheckAbs)) {
      try {
        bridgeCheck = safeJsonRead(portalBridgeCheckAbs);
        emit('portal.gate.bridge.check.read', { ok: true, path: portalBridgeCheckRel });
      } catch (err) {
        failures.push(`invalid portal bridge check json: ${String(err.message || err)}`);
        emit('portal.gate.bridge.check.read', { ok: false, path: portalBridgeCheckRel });
      }
    }
  }

  // Verify digests when available in manifest outputs.
  if (manifest && typeof manifest.outputs === 'object' && manifest.outputs !== null) {
    for (const req of fileChecks) {
      if (!req.exists) continue;
      const direct = manifest.outputs[req.rel] || null;
      const byPath = Object.values(manifest.outputs).find((v) => v && v.path === req.rel) || null;
      const entry = direct || byPath;
      if (entry && entry.sha256) {
        if (
          req.rel === 'build-replay-manifest.json' &&
          entry.sha256_scope === 'pre-self-entry'
        ) {
          emit('portal.gate.digest', {
            path: req.rel,
            expected: entry.sha256,
            actual: null,
            ok: true,
            skipped: 'pre-self-entry'
          });
          continue;
        }
        const actual = sha256File(req.abs);
        const ok = String(entry.sha256) === actual;
        emit('portal.gate.digest', { path: req.rel, expected: entry.sha256, actual, ok });
        if (!ok) failures.push(`digest mismatch: ${req.rel}`);
      }
    }
  }

  if (bridgeScene && bridgeCheck) {
    const bridgePass = bridgeCheck.pass === true;
    emit('portal.gate.bridge.pass', { pass: bridgePass });
    if (!bridgePass) {
      failures.push('portal bridge check failed (pass=false)');
    }

    const sceneActual = sha256File(portalSceneAbs);
    const sceneDigestFromBridgeCheck =
      bridgeCheck.outputs &&
      bridgeCheck.outputs['portal-scene.json'] &&
      typeof bridgeCheck.outputs['portal-scene.json'].sha256 === 'string'
        ? bridgeCheck.outputs['portal-scene.json'].sha256
        : null;
    if (!sceneDigestFromBridgeCheck) {
      failures.push('portal bridge check missing outputs.portal-scene.json.sha256');
    } else if (sceneDigestFromBridgeCheck !== sceneActual) {
      failures.push('portal scene digest mismatch against portal bridge check');
    }
    emit('portal.gate.bridge.scene.digest', {
      expected: sceneDigestFromBridgeCheck,
      actual: sceneActual,
      ok: sceneDigestFromBridgeCheck === sceneActual
    });

    const ndjsonManifestDigest = digestForManifestPath(manifest, 'build-replay.ndjson');
    const svgManifestDigest = digestForManifestPath(manifest, 'build-replay.svg');
    const sceneNdjsonDigest =
      bridgeScene.inputs &&
      bridgeScene.inputs.ndjson &&
      typeof bridgeScene.inputs.ndjson.sha256 === 'string'
        ? bridgeScene.inputs.ndjson.sha256
        : null;
    const sceneSvgDigest =
      bridgeScene.inputs &&
      bridgeScene.inputs.svg &&
      typeof bridgeScene.inputs.svg.sha256 === 'string'
        ? bridgeScene.inputs.svg.sha256
        : null;

    if (!sceneNdjsonDigest) failures.push('portal scene missing inputs.ndjson.sha256');
    if (!sceneSvgDigest) failures.push('portal scene missing inputs.svg.sha256');
    if (ndjsonManifestDigest && sceneNdjsonDigest && ndjsonManifestDigest !== sceneNdjsonDigest) {
      failures.push('portal scene ndjson digest mismatch against build manifest');
    }
    if (svgManifestDigest && sceneSvgDigest && svgManifestDigest !== sceneSvgDigest) {
      failures.push('portal scene svg digest mismatch against build manifest');
    }
    emit('portal.gate.bridge.inputs.digest', {
      ndjson_manifest: ndjsonManifestDigest,
      ndjson_scene: sceneNdjsonDigest,
      svg_manifest: svgManifestDigest,
      svg_scene: sceneSvgDigest,
      ok:
        Boolean(sceneNdjsonDigest && sceneSvgDigest) &&
        (!ndjsonManifestDigest || ndjsonManifestDigest === sceneNdjsonDigest) &&
        (!svgManifestDigest || svgManifestDigest === sceneSvgDigest)
    });

    const bridgeCheckNdjsonDigest =
      bridgeCheck.inputs && typeof bridgeCheck.inputs.ndjson_sha256 === 'string'
        ? bridgeCheck.inputs.ndjson_sha256
        : null;
    const bridgeCheckSvgDigest =
      bridgeCheck.inputs && typeof bridgeCheck.inputs.svg_sha256 === 'string'
        ? bridgeCheck.inputs.svg_sha256
        : null;
    if (sceneNdjsonDigest && bridgeCheckNdjsonDigest && sceneNdjsonDigest !== bridgeCheckNdjsonDigest) {
      failures.push('portal bridge check ndjson digest mismatch against portal scene');
    }
    if (sceneSvgDigest && bridgeCheckSvgDigest && sceneSvgDigest !== bridgeCheckSvgDigest) {
      failures.push('portal bridge check svg digest mismatch against portal scene');
    }
    emit('portal.gate.bridge.check.inputs', {
      ndjson_scene: sceneNdjsonDigest,
      ndjson_check: bridgeCheckNdjsonDigest,
      svg_scene: sceneSvgDigest,
      svg_check: bridgeCheckSvgDigest,
      ok:
        (!sceneNdjsonDigest || !bridgeCheckNdjsonDigest || sceneNdjsonDigest === bridgeCheckNdjsonDigest) &&
        (!sceneSvgDigest || !bridgeCheckSvgDigest || sceneSvgDigest === bridgeCheckSvgDigest)
    });

    // Path sandbox on avatar sources inside the bridge scene payload.
    if (Array.isArray(bridgeScene.entities)) {
      for (let i = 0; i < bridgeScene.entities.length; i += 1) {
        const entity = bridgeScene.entities[i];
        const source = entity && entity.avatar && typeof entity.avatar.source === 'string'
          ? entity.avatar.source
          : null;
        if (!source) continue;
        if (isUnsafeRelativePath(source)) {
          failures.push(`unsafe portal scene avatar source at entity[${i}]: ${source}`);
        }
      }
    }
  }

  const requiredPresent = fileChecks.every((f) => f.exists);
  const pass = requiredPresent && failures.length === 0;

  const outJson = {
    schema_version: 1,
    bundle_dir: bundleDir,
    required_files: required,
    required_present: requiredPresent,
    pass,
    failures,
    verified_badge_allowed: pass,
    optional_bridge_attached: optionalBridgeAttached,
    optional_bridge_validated: Boolean(bridgeScene && bridgeCheck),
    digests: Object.fromEntries(fileChecks.filter((f) => f.exists).map((f) => [f.rel, sha256File(f.abs)]))
  };

  emit('portal.gate.end', {
    pass,
    failures: failures.length,
    required_present: requiredPresent
  });

  const jsonPath = path.join(outDir, 'portal-gate.json');
  const ndjsonPath = path.join(outDir, 'portal-gate.ndjson');

  fs.writeFileSync(jsonPath, `${JSON.stringify(outJson, null, 2)}\n`);
  fs.writeFileSync(ndjsonPath, `${events.map((e) => JSON.stringify(e)).join('\n')}\n`);

  process.stdout.write(`${JSON.stringify({ pass, json: jsonPath, ndjson: ndjsonPath })}\n`);
  if (!pass) process.exit(2);
}

main();
