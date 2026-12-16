# Core Parser Module

The core parser (`crates/berry-core/`) reads the lockfiles Yarn v3/v4 write.
It produces `u32` span tables over the input, so a parse allocates a constant
handful of buffers and accessors are borrowed views.

## Module Structure

```
crates/berry-core/src/
├── lib.rs             # crate-root API: parse(_with), parse_bytes(_with), parse_file(_with), re-exports
├── options.rs         # ParseOptions, CompactFeatures, InstanceGraphVersion, PreambleMetadata
├── file.rs            # (private) parse_file: mmap (non-empty regular files) or read(2) fallback, FileError
├── lockfile.rs        # (private) owning Lockfile<'a>, Buffers, Entries iterator, Metadata
├── record.rs          # (private) #[repr(transparent)] offset/length/row newtypes, Span, hot EntryRec + cold side records
├── table.rs           # (private) span-table slabs: one uninitialized Vec<T> per kind per parse, one window per chunk
├── pipeline.rs        # (private) chunk plan, parallel chunk scans (rayon) with fused UTF-8 validation, stitch
├── scan.rs            # (private) entry grammar scanned into span tables via PairWindow structural bitmasks
├── scan/preamble.rs   # (private) banner comment and __metadata header block scanner
├── scan/simd.rs       # (private) 64-byte structural ':' / '\n' bitmask backends (SSE2, NEON, portable)
├── derive.rs          # (private) two-pass parallel compact npm/workspace resolution derivation
├── utf8.rs            # (private) SIMD 64-byte ASCII fast path + UTF-8 chunk validation
├── view.rs            # (private) EntryView, list views (Descriptors, Dependencies, Bins, ...), LinkType, DependencyMeta
├── graph.rs           # (private) embedded instance-graph views (Virtuals, Overrides, WorkspacePath)
├── semver_range.rs    # (private) workspace descriptor range matching
├── workspace.rs       # (private) pooled parallel workspace edge planning and in-place table hydration
├── workspace/fs.rs    # (private, workspace-manifests) scoped root-fd openat + bounded worker manifest buffers
├── workspace/json.rs  # (private, workspace-manifests) SIMD fast package.json scanner + serde_json fallback
├── workspace/tests.rs # (private, test) workspace edge hydration unit tests
├── error.rs           # (private) 8-byte Error { offset, kind }, lazy line/column + description
└── ident.rs           # Ident, Range, Protocol, Descriptor, Locator (views over the source text)
```

## Parsing pipeline

1. `scan::preamble` checks the two header comment lines and reads `__metadata`
   (`version`, `cacheKey`, and optional `instanceGraph` / `compactLockfile`).
2. `scan::entry` reads one entry in the shape Yarn writes: a key line (`a@1:`,
   `"a@1, b@2":` or, for keys over 1024 bytes, `? "..."` and a `:` line), then
   two-space `key: value` lines and four-space blocks (`dependencies`,
   `peerDependencies`, `bin`, nested `dependenciesMeta` / `peerDependenciesMeta`,
   and optional `instanceGraph` blocks). Keys are recognised by leading-byte
   dispatch plus a single-byte disambiguator and literal prefix check, and
   structural `':'` / `'\n'` positions are indexed 64 bytes at a time via
   `PairWindow` (`scan/simd.rs`: SSE2 on `x86_64`, NEON on `aarch64`, portable
   fallback elsewhere).
3. An unknown property key is `ErrorKind::UnknownProperty` and a `linkType`
   other than `hard`/`soft` is `ErrorKind::InvalidLinkType`. Any other text that
   is not an entry ends the parse there: `Lockfile::remaining` is the rest.
   Input Yarn does not write (CRLF, tabs, inline meta, top-level
   `resolutions:` blocks, ...) never panics, hangs or causes UB, but its result
   is unspecified.
4. Bodies are cut into two chunks per rayon thread (one chunk on a one-thread
   pool), at entry starts (blank line + non-whitespace byte), and scanned in
   parallel. For byte/file inputs (`parse_bytes`, `parse_file`), per-chunk UTF-8
   validation (`utf8::first_invalid_in_chunk`) runs inside each worker right
   before scanning that chunk while its slice is resident in L1/L2 cache,
   preserving exact `std::str::from_utf8` error offsets. A sequential stitch
   walks the chunks with the position the sequential loop would be at: chunks
   starting there are used as they are, chunks behind it are cleared, others are
   scanned again from it. The result is identical to a sequential parse for
   every split, including the stop and error point.
5. The per-chunk span tables ("segments") are the final storage of the
   returned `berry::Lockfile`; every accessor (`EntryView::dependencies()`,
   `Descriptor::ident()`, ...) slices the source text on access. Hot entry
   fields (`descs`, `deps`, `version`, `resolution`, `checksum`, `integrity`,
   packed `flags`, and side-table indices) live in 56-byte `EntryRec` rows while infrequently
   populated fields (`peerDependencies`, `bin`, custom `languageName`,
   `conditions`, `dependenciesMeta`, `peerDependenciesMeta`, and `instanceGraph`
   ranges) live in on-demand `ExtrasRec` / `GraphRec` side tables. Each active
   table kind allocates a single uninitialized `Vec<T>` slab sized from chunk
   byte counts and initialized directly by worker threads without zero-fill page
   faults, so a standard parse makes 9 allocations (`1` segment vector + `8`
   standard slabs) whatever the number of chunks, threads or entries, and none
   with `parse_with` and recycled `Buffers`. A table that outgrows its window
   moves to its own vector.

Lists keep source order and duplicates; `Dependencies::get`, `Bins::get` and
`Dependencies::last_wins` give the 0.6 (`HashMap`, last wins) semantics.

The tests in `crates/berry-test` compare the sequential, chunked, parallel,
byte and file APIs across lockfile fixtures, and check that malformed and
mutated inputs parse without a panic.

## Known limitations

Edge cases outside normal lockfile use; none needs action in CI or local dev.

- Parsing panics if the global rayon pool cannot spawn its threads (rayon's own behaviour).
- `parse_file` on a non-regular file (pipe, device) reads it to the end before the size check.
- Inputs over ~100 MB that are not a lockfile can make large up-front table reservations (sized from the input length).
- `parse` called from inside a rayon task waits with `join`, so that worker may run other queued tasks meanwhile (normal rayon behaviour).
- node-bindings `parse(Buffer)`: do not pass a `SharedArrayBuffer`-backed buffer that a Worker mutates during the call.
- The error detail string (offending key, found value) is not length-capped.
- `parse_file` maps non-empty regular files: see its docs for the caller contract while Yarn rewrites `yarn.lock`.

## Usage Examples

### Basic Parsing

```rust
let content = std::fs::read_to_string("yarn.lock")?;
match berry::parse(&content) {
    Ok(lockfile) => {
        println!("Packages: {}", lockfile.len());
        println!("Version: {}", lockfile.metadata().version);
    }
    Err(e) => eprintln!("Parse error: {}", e.describe(&content)),
}
```

### Access Package Data

```rust
for entry in &lockfile {
    for d in entry.descriptors() {
        println!("{d} -> {:?}", entry.version());
    }
    // source order, duplicates kept; `last_wins()` gives the 0.6 map contents
    for dep in entry.dependencies().last_wins() {
        println!("  {}@{}", dep.ident(), dep.range());
    }
}
```
