'use strict';

const { spawnSync } = require('node:child_process');
const { copyFileSync, readFileSync, rmSync } = require('node:fs');
const { dirname, resolve } = require('node:path');

function execute(command, args) {
  const { error, status } = spawnSync(command, args, { stdio: 'inherit' });
  if (error) throw error;
  if (status !== 0) process.exit(status ?? 1);
}

const [mode, ...args] = process.argv.slice(2);
if (!['release', 'debug'].includes(mode)) throw new Error('Expected release or debug');
const packageDir = resolve(__dirname, '../..');
const sidecar = resolve(packageDir, 'berry-v8.node');
rmSync(sidecar, { force: true });
const cliManifest = require.resolve('@napi-rs/cli/package.json');
const { bin: { napi } } = JSON.parse(readFileSync(cliManifest, 'utf8'));
const options = ['build', '--platform', '--esm', '--pipe', 'prettier --write'];
if (mode === 'release') options.push('--release', '--strip');
execute(process.execPath, [resolve(dirname(cliManifest), napi), ...options, ...args]);

const target = args.find(arg => arg.startsWith('--target='))?.slice('--target='.length) ??
  (args.includes('--target') ? args[args.indexOf('--target') + 1] : 'x86_64-unknown-linux-gnu');
if (process.platform === 'linux' && process.arch === 'x64' &&
    process.version === 'v24.24.0' && process.versions.v8 === '13.6.233.17-node.66' &&
    target === 'x86_64-unknown-linux-gnu') {
  execute('bash', [resolve(__dirname, 'build.sh')]);
  copyFileSync(resolve(__dirname, 'build/berry-v8-research.node'), sidecar);
}
