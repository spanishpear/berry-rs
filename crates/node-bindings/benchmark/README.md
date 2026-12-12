# Node lockfile parser benchmark

Build the native addon in release mode. Install exactly the JS parser and dependency versions
from the [Yarn 4.19.0 tag](https://github.com/yarnpkg/berry/tree/%40yarnpkg/cli/4.19.0):

```sh
cargo build --release --locked -p berry-node-bindings
cp target/release/libberry_node_bindings.so /tmp/berry.node # Linux; use your platform's addon on other systems
deps=$(mktemp -d)
npm install --prefix "$deps" --ignore-scripts @yarnpkg/parsers@3.1.0 js-yaml@4.3.0 tslib@2.6.2
node --max-old-space-size=3072 crates/node-bindings/benchmark/compare-parsers.cjs \
  /tmp/berry.node "$deps/node_modules/@yarnpkg/parsers" /path/to/yarn.lock
```

The harness checks full and selected object equality before timing, loads the lockfile
outside the timing loop, and starts a fresh Node process per mode. It reports the
fixture hash, Node version, medians and p95s. Optional trailing arguments set the
sample and warmup counts. Run native and JS on the same idle host, repeat the
subprocess runs, and keep the inputs pinned. For CI gates, compare repeated runs
on the same runner type rather than one local snapshot.

Public real lockfiles:

- [Backstage](https://github.com/backstage/backstage/blob/88c67c991eb49dbd137aa7d2c8af58157df86bc1/yarn.lock)
- [Fluent UI](https://github.com/microsoft/fluentui/blob/7f3f5ea258edc85bc2181dd27f47c24def198c8a/yarn.lock)
- [Strapi](https://github.com/strapi/strapi/blob/de396317f65d847a50a6e7770184b67595b582c4/yarn.lock)

Use the repository's `berry-gen` with seed 12517137 for a separate 24 MB stress test.
The JSON reference serializes Yarn's already-parsed object before timing. It measures
UTF-8 decode and V8 JSON parsing, not Yarn startup, resolution, or any Yarn JSON
lockfile format. The selected-entry run returns metadata and at most 100 package keys
and is deliberately not the same workload as a full parse.
