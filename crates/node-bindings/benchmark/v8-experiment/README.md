# Default V8 materializer (draft)

The normal package entry uses a C++ fast path automatically on Linux x86-64
with **Node 24.24.0 / V8 13.6.233.17-node.66**, when the matching sidecar was
built with the package. The package's normal build produces and includes
the sidecar automatically on that lane; no API flag or environment variable
is needed to use it. The existing N-API path remains the default everywhere
else and handles Unicode, invalid input and unsupported extension syntax.
No Rust parser implementation or CI jobs change.

The sidecar uses public V8 C++ APIs, not stable Node-API. Do not publish it as
a generic or cross-version binary. It accepts only an immutable string and
does not expose the Rust↔C++ tape or accept user callbacks. Both sides use
private bounded scratch, V8 creates ordinary copied strings and own data
properties, and exceptions cannot cross the Rust/C boundary. Unsupported or
over-budget encodes fall back to the existing path from the package entry.
The result is a fresh, mutable JS object.

## Build and check

From the repository root on the supported lane:

    yarn install --immutable
    yarn build --target x86_64-unknown-linux-gnu
    node crates/node-bindings/benchmark/v8-experiment/run.mjs /path/to/yarn.lock verify

The optional NODE_HEADERS build variable points to a locally cached exact
Node include/node folder. Without it, the Linux build downloads the official
Node v24.24.0 header archive and verifies the checked-in SHA-256. Building
the sidecar requires Cargo, Bash and a C++20 compiler (default g++).
The check confirms that the normal entry actually takes the V8 path, matches
the JSON bridge's values and order, preserves mutability and falls back for
Unicode or invalid input.

For measurement with an already loaded Buffer, run the baseline and normal
entry in separate processes with the same CPU limits:

    driver=crates/node-bindings/benchmark/v8-experiment/run.mjs
    RAYON_NUM_THREADS=4 node --max-old-space-size=3072 "$driver" /path/to/yarn.lock baseline 31
    RAYON_NUM_THREADS=4 node --max-old-space-size=3072 "$driver" /path/to/yarn.lock v8 31

The driver reports p50, p95 and peak RSS after nine warmups. For cold first
calls, use cold-baseline and cold-v8 in fresh processes. The parse timer
includes Buffer-to-string conversion, owned copies and object construction;
it excludes the file read.

The previous 23,906,402-byte synthetic research fixture (SHA-256
8a392476559d61d7dc4269e1312e8e4907e890297bac0ee7c7748f1ac4712700,
seed 12517137) reached **116.4 ms warm median** with a separate
Zen 3 PGO/LTO build, 177–195 ms warm p95, and **173.2 ms stock cold
median**. This draft deliberately uses a safer owned-string boundary,
bounded private scratch and a generic build without nursery or PGO flags;
the prior prototype results are not claims for this package entry.

## Release blocker

The repository's reusable publishing workflows are not enabled in CI and
currently build/upload only the Node-API artifacts on Node 22. A supported
local package build has the default fast path; the existing suspended
registry release pipeline does not yet carry the Node 24 sidecar and must
not be assumed to publish the optimization. This draft does not re-enable
publishing, change workflow permissions or add runner jobs.
