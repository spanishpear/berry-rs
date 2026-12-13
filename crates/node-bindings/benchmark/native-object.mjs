import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { cpus } from 'node:os';
import { resolve } from 'node:path';
import { performance } from 'node:perf_hooks';
import { Worker } from 'node:worker_threads';

const [oldAddon, newAddon, file, mode = 'verify', sampleArg = '15'] = process.argv.slice(2);
if (!oldAddon || !newAddon || !file ||
    !['verify', 'baseline', 'native', 'baseline-use', 'native-use', 'cold-baseline', 'cold-native'].includes(mode)) {
  throw new Error('Usage: native-object.mjs BASELINE_ADDON CANDIDATE_ADDON LOCKFILE MODE [SAMPLES]');
}

const require = createRequire(import.meta.url);
const input = readFileSync(file);
const baseline = require(resolve(oldAddon)).parseObject;
// Exercise the unmodified package loader and the default native entrypoint.
process.env.NAPI_RS_NATIVE_LIBRARY_PATH = resolve(newAddon);
const { parseObject: native } = await import('../index.js');

function requireNative(fn) {
  const jsonParse = JSON.parse;
  JSON.parse = () => { throw new Error('Unexpected use of the JSON fallback'); };
  try { return fn(); } finally { JSON.parse = jsonParse; }
}

const info = {
  node: process.version,
  cpu: cpus()[0]?.model,
  bytes: input.length,
  sha256: createHash('sha256').update(input).digest('hex'),
};

if (mode === 'verify') {
  const result = requireNative(() => native(input));
  const expected = baseline(input);
  assert.throws(
    () => native(Buffer.from(new SharedArrayBuffer(8))),
    /Buffer backed by non-shared memory/,
  );
  assert.deepStrictEqual(result, expected);
  assert.equal(JSON.stringify(result), JSON.stringify(expected), 'object key order must match');
  const independent = native(input);
  const first = Object.keys(result).find(key => key !== '__metadata');
  if (first) {
    result[first].testMutability = true;
    assert.equal(independent[first].testMutability, undefined);
  }
  for (const invalid of [Buffer.from([0xff, 0xfe]), Buffer.from('invalid lockfile')]) {
    let baselineError;
    try { baseline(invalid); } catch (error) { baselineError = error.message; }
    assert(baselineError);
    assert.throws(() => native(invalid), { message: baselineError });
  }
  if (input.length < 500_000) {
    const worker = new Worker(`
      const { parentPort, workerData } = require('node:worker_threads');
      const parser = require(workerData.addon).parseObject;
      JSON.parse = () => { throw new Error('Unexpected JSON fallback in worker'); };
      parentPort.postMessage(parser(Buffer.from(workerData.input)));
    `, { eval: true, workerData: { addon: resolve(newAddon), input } });
    await new Promise((ready, fail) => {
      worker.once('message', result => { try { assert.deepStrictEqual(result, expected); ready(); } catch (error) { fail(error); } });
      worker.once('error', fail);
    });
  }
  console.log(JSON.stringify({ ...info, packageKeys: Object.keys(expected).length - 1, native: true, parity: true }));
} else {
  const cold = mode.startsWith('cold-');
  const fromRust = mode.includes('native');
  const use = mode.endsWith('-use');
  const parse = fromRust ? native : baseline;
  const warmups = cold ? 0 : 5;
  const samples = cold ? 1 : Number(sampleArg);
  assert(Number.isInteger(samples) && samples > 0);
  let sink = 0;
  function run() {
    const lockfile = parse(input);
    if (use) {
      for (const key of Object.keys(lockfile)) {
        const pkg = lockfile[key];
        sink += pkg.resolution?.length ?? 0;
        if (pkg.dependencies) sink += Object.keys(pkg.dependencies).length;
      }
    }
    return lockfile.__metadata;
  }
  for (let i = 0; i < warmups; i++) {
    assert(fromRust && i === 0 ? requireNative(run) : run());
  }
  const ms = [];
  for (let i = 0; i < samples; i++) {
    const start = performance.now();
    const metadata = run();
    ms.push(performance.now() - start);
    assert(metadata);
  }
  ms.sort((a, b) => a - b);
  console.log(JSON.stringify({ ...info, mode, warmups, samples, sink,
    p50Ms: ms[Math.floor(samples / 2)], p95Ms: ms[Math.ceil(samples * .95) - 1],
    maxRssMiB: process.resourceUsage().maxRSS / 1024 }));
}
