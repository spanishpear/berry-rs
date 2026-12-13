# Rust-only default object materialization (draft)

On Linux GNU and the tested Node 24.24.0 runtime, the existing parseObject
export probes Node’s experimental bulk object symbol. If available it uses
the Rust-only Node-API builder automatically. It bulk-builds the root and
larger maps, and defines own data properties on normal JS objects for small
shapes. No C++ source, sidecar, caller tape, callback, parser-core change,
heap tuning, new dependency, package-script, or CI change is needed. Other
Node/OS versions and inputs outside the fast path's budget keep the existing
stable JSON bridge. parseSelected is unchanged.

The implementation uses documented opaque N-API handles, not Rust casts of
Node handles to V8 types. Only documented function symbols are dynamically
resolved; a missing symbol never becomes a hard runtime dependency. The
experimental ABI is restricted to the exact tested Node release on purpose.
Property helpers use a fresh ordinary object’s prototype. They create own
data properties, not setters. Child object handles escape their scopes
before the scopes close, and caches do not cross callbacks or isolates.

Node header for the exact C ABI:
https://github.com/nodejs/node/blob/v24.24.0/src/js_native_api.h
Runtime implementation:
https://github.com/nodejs/node/blob/v24.24.0/src/js_native_api_v8.cc

## Reproduce locally

Build the stable addon from the base commit and this candidate with Cargo
in release mode, and save the resulting shared objects as separate .node
files. The checked-in benchmark README documents pinned public fixtures and
the synthetic generator. The synthetic lock is 23,906,402 bytes, seed
12517137, SHA-256 8a392476559d61d7dc4269e1312e8e4907e890297bac0ee7c7748f1ac4712700.

    driver=crates/node-bindings/benchmark/native-object.mjs
    node "$driver" /tmp/baseline.node /tmp/candidate.node /tmp/yarn.lock verify
    RAYON_NUM_THREADS=4 node --max-old-space-size=3072 "$driver" /tmp/baseline.node /tmp/candidate.node /tmp/yarn.lock baseline 15
    RAYON_NUM_THREADS=4 node --max-old-space-size=3072 "$driver" /tmp/baseline.node /tmp/candidate.node /tmp/yarn.lock native 15

The verify mode fails if the package entry accidentally takes the JSON
fallback. It checks values, order, independent mutability, error parity and
small-fixture worker isolates. For full parse followed by reading every
resolution and dependency map, compare baseline-use and native-use. For a
first parse with no warm-ups, run cold-baseline and cold-native in new
processes. File I/O and addon loading are outside all timings.

This replaces the earlier C++ draft, not the stable JSON fallback. The old
C++ prototype's 116.4 ms warmed result does not apply to this path. Keep the
PR draft until measured latency and memory justify rolling out the change.
