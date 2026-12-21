# Rust-only object materialization (draft)

The default `parseObject(Buffer)` uses an opaque Node-API object builder on
Linux GNU with the tested Node 24.24.0 runtime. For ASCII lockfiles at least
512,000 bytes, Rust workers prepare a compact private field tape before the
calling isolate constructs the final, fully materialized JavaScript object.
The core Yarn parser and `parseSelected` are unchanged. No C++ addon,
private V8 ABI, opt-in switch, or JavaScript decoder ships with this PR.

The workers index repeated dependency names and short scalar values before
the V8 thread starts creating objects. The renderer can then reuse a live,
immutable string handle by index rather than hash or compare the same string
again. The tables and tape are bounded, the scratch buffer is reused on the
calling thread, and no V8 handle crosses a thread or survives the call.
Package objects use ordinary writable, enumerable, configurable own data
properties. Dynamic maps and the root can use Node's bulk allocation path.

Inputs outside the tape budget, non-ASCII inputs, and small inputs retain
the direct Rust builder. Other runtimes keep the original JSON bridge
rather than calling an untested experimental ABI. `parseObject` rejects a
Buffer backed by shared memory before borrowing its bytes; Rust workers
must not read memory another JavaScript isolate can mutate concurrently.

Node [ABI declaration](https://github.com/nodejs/node/blob/v24.24.0/src/js_native_api.h)
and [implementation](https://github.com/nodejs/node/blob/v24.24.0/src/js_native_api_v8.cc).

## Reproduce and verify

Build both addons in release mode and save the resulting library as a
`.node` file. The [benchmark README](README.md) identifies the pinned real
lockfiles and the generator. The exact 24 MB fixture is 23,906,402 bytes,
seed 12517137, with SHA-256
`8a392476559d61d7dc4269e1312e8e4907e890297bac0ee7c7748f1ac4712700`.

    driver=crates/node-bindings/benchmark/native-object.mjs
    node "$driver" /tmp/baseline.node /tmp/candidate.node /tmp/yarn.lock verify
    node --max-old-space-size=3072 "$driver" /tmp/baseline.node /tmp/candidate.node /tmp/yarn.lock baseline-use 15
    node --max-old-space-size=3072 "$driver" /tmp/baseline.node /tmp/candidate.node /tmp/yarn.lock native-use 15

The verification driver exercises the package loader and fails if the tested
native run silently uses the JSON bridge. It compares the complete graph,
serialized key order, independent mutation, errors, and a worker isolate.
The benchmark excludes file I/O and addon loading. Use fresh processes for
first-call comparisons; compare both `parseObject` and parse followed by
reading every package resolution and enumerating dependency keys.

The earlier C++ reference is a benchmark control, not a package dependency.
Do not infer a 125 ms result from this draft's relative timings.

## Experimental results

On the official Linux x64 Node 24.24.0 binary, an alternating, matched run
of the generic Rust build and the PGO C++ control gave these medians.
The work timed includes parsing and reading every package resolution and
dependency key list; the checksums of the traversals matched.

| Workload | C++ control | Rust-only Node-API | Samples per variant |
| --- | ---: | ---: | ---: |
| Exact 24 MB fixture | 2,233 ms | 2,112 ms | 11 |
| Rotation of Backstage, Fluent UI and Strapi | 27.7 ms | 32.4 ms | 15 |

The median of the per-round Rust/C++ ratios was **1.025** on the large
fixture and **1.174** across the public fixture rotation. On the large
fixture the separate parse-phase medians were 1,429 and 1,741 ms, so this
is not parse-only parity. The machine was heavily variable; report
matched ratios and repeated workloads rather than treating these absolute
times as release performance. An earlier selective string-index experiment
reused 422,377 handles on the target without changing the output object.

### ASCII tape replay

Each shard already has an atom table. The replay path uses that table
directly rather than rechecking ASCII and hashing each newly defined
string a second time on the Node thread. The non-tape path keeps the
general string cache and Unicode support.

With the official Node 24.24 Linux x64 build, two alternating 11-round
parse-only runs on the same 24 MB input showed the replay change at
**0.946×** and **0.951×** the previous Rust latency by per-round median.
The C++ comparison varied: **1.138×** and **0.909×** in those two runs.
The C++ process medians were 1,057 ms and 651 ms respectively, so neither
run verifies the historical 125 ms target. On 18 rotating real-lockfile
parse-and-read rounds the paired ratio against previous Rust was **0.921×**.

The candidate matched the complete output, serialized key order, and
prototype for the 24 MB fixture and Backstage, Fluent UI and Strapi. It
also matched the existing Rust output when a skewed synthetic lockfile
exceeded one tape shard's budget and fell back to direct materialization.

Two more independent 11-round runs compared the same flag-free build
with both the draft and a variant that kept a short-value cache. The
flag-free build's paired ratios against the previous draft were 0.785×
and 0.813×. Against C++ they were 1.030× and 0.853×. The latter run
selected an affinity mask using idle CPU counters before any timings;
both implementations used the same mask. The alternative string cache
and pipelined reader were not adopted. These experiments support a
repeatable improvement over the previous draft, but the C++ comparison
still varies by runner conditions.
