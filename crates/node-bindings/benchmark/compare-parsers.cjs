// Usage: node --max-old-space-size=3072 compare-parsers.cjs <addon-or-loader> <yarn-parser-module> <lockfile> [samples] [warmups]
'use strict';

const assert = require('node:assert/strict');
const { createHash } = require('node:crypto');
const { readFileSync } = require('node:fs');
const { availableParallelism } = require('node:os');
const { resolve } = require('node:path');
const { performance } = require('node:perf_hooks');
const { pathToFileURL } = require('node:url');
const { spawnSync } = require('node:child_process');

const [addonPath, yarnPath, fixture, samplesArg = '15', warmupsArg = '4', mode] = process.argv.slice(2);
const samples = Number(samplesArg);
const warmups = Number(warmupsArg);
if (!addonPath || !yarnPath || !fixture || !Number.isInteger(samples) || samples <= 0 ||
    !Number.isInteger(warmups) || warmups < 0) {
  throw new Error('Expected addon path, Yarn parser path, lockfile path, and optional sample/warmup counts');
}

async function main() {
  const modes = ['verify', 'berry', 'yarn-buffer', 'yarn-string', 'json-buffer', 'selected'];
  if (!mode) {
    // Use a fresh heap for each mode and avoid timing multiple parsers in parallel.
    for (const name of modes) {
      const result = spawnSync(process.execPath,
        [...process.execArgv, __filename, addonPath, yarnPath, fixture, samplesArg, warmupsArg, name],
        { stdio: 'inherit' });
      if (result.error) throw result.error;
      if (result.status !== 0) process.exit(result.status ?? 1);
    }
    return;
  }
  const berry = addonPath.endsWith('.node')
    ? require(resolve(addonPath))
    : await import(pathToFileURL(resolve(addonPath)).href);
  const yarn = require(resolve(yarnPath));
  const bytes = readFileSync(fixture);
  const text = bytes.toString('utf8');
  function samplesOf(source) {
    const keys = Object.keys(source).filter(key => key !== '__metadata');
    const count = Math.min(100, keys.length);
    return Array.from({ length: count }, (_, i) => keys[Math.floor(i * keys.length / count)]);
  }
  const info = {
    fixture, bytes: bytes.length,
    sha256: createHash('sha256').update(bytes).digest('hex'),
    node: process.version, parallelism: availableParallelism(),
  };
  if (mode === 'verify') {
    const source = yarn.parseSyml(text);
    const selected = samplesOf(source);
    const json = Buffer.from(JSON.stringify(source));
    assert.deepEqual(berry.parseObject(bytes), source);
    assert.deepEqual(berry.parseSelected(bytes, selected), {
      __metadata: source.__metadata,
      ...Object.fromEntries(selected.map(key => [key, source[key]])),
    });
    assert.deepEqual(JSON.parse(json.toString('utf8')), source);
    console.log(JSON.stringify({ ...info, mode, packages: Object.keys(source).length - 1, jsonBytes: json.length, equivalent: true }));
    return;
  }
  const json = mode === 'json-buffer' ? Buffer.from(JSON.stringify(yarn.parseSyml(text))) : undefined;
  const selected = mode === 'selected' ? samplesOf(yarn.parseSyml(text)) : undefined;
  const run = {
    berry: () => berry.parseObject(bytes),
    'yarn-buffer': () => yarn.parseSyml(bytes.toString('utf8')),
    'yarn-string': () => yarn.parseSyml(text),
    'json-buffer': () => JSON.parse(json.toString('utf8')),
    selected: () => berry.parseSelected(bytes, selected),
  }[mode];
  for (let i = 0; i < warmups; i++) run();
  const measured = [];
  for (let i = 0; i < samples; i++) {
    const start = performance.now();
    const result = run();
    measured.push(performance.now() - start);
    assert(result.__metadata);
  }
  measured.sort((a, b) => a - b);
  const p50 = (measured[Math.floor((samples - 1) / 2)] + measured[Math.ceil((samples - 1) / 2)]) / 2;
  console.log(JSON.stringify({
    ...info, mode, samples, warmups, p50, p95: measured[Math.ceil(samples * .95) - 1],
    jsonBytes: json?.length, selectedPackages: selected?.length,
  }));
}

main().catch(error => {
  console.error(error);
  process.exitCode = 1;
});
