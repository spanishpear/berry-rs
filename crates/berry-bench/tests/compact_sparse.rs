//! Compact generator coverage, including in-memory workspace-edge hydration.

use berry_bench::synth::{
  Format, Profile, Target, generate, generate_compact_sparse_with_edges, generate_with_format,
};
use std::alloc::{GlobalAlloc, Layout, System};
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering::Relaxed};

struct CountAlloc;

static ALLOCATIONS: AtomicUsize = AtomicUsize::new(0);
static TEST_LOCK: Mutex<()> = Mutex::new(());

#[global_allocator]
static ALLOCATOR: CountAlloc = CountAlloc;

// SAFETY: All allocation and deallocation operations forward unchanged to
// `System`; the atomic counter never touches the allocated memory.
unsafe impl GlobalAlloc for CountAlloc {
  unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
    ALLOCATIONS.fetch_add(1, Relaxed);
    // SAFETY: Delegate allocation to the system allocator.
    unsafe { System.alloc(layout) }
  }

  unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
    ALLOCATIONS.fetch_add(1, Relaxed);
    // SAFETY: Delegate allocation to the system allocator.
    unsafe { System.alloc_zeroed(layout) }
  }

  unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
    // SAFETY: The pointer was allocated by System.
    unsafe { System.dealloc(ptr, layout) }
  }

  unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, size: usize) -> *mut u8 {
    ALLOCATIONS.fetch_add(1, Relaxed);
    // SAFETY: The pointer was allocated by System.
    unsafe { System.realloc(ptr, layout, size) }
  }
}

#[test]
fn compact_is_deterministic_and_standard_api_is_unchanged() {
  let _lock = TEST_LOCK.lock().unwrap();
  let profile = Profile::default();
  for (seed, size) in [(0, 1), (7, 300), (0x00BE_FF11, 2_000)] {
    let target = Target::Entries(size);
    let old = generate(seed, target, &profile).0;
    let explicit = generate_with_format(seed, target, &profile, Format::Standard).0;
    assert_eq!(old, explicit);
    let (compact, _, edges) = generate_compact_sparse_with_edges(seed, target, &profile);
    assert_eq!(
      compact,
      generate_with_format(seed, target, &profile, Format::CompactSparse).0
    );
    assert_eq!(
      edges,
      generate_compact_sparse_with_edges(seed, target, &profile).2
    );
    let parsed = berry::ParseOptions::extended().parse(&compact).unwrap();
    assert_eq!(parsed.remaining(), "");
    assert_eq!(parsed.len(), size);
    assert_eq!(parsed.__spills(), 0);
    assert!(parsed.has_instance_graph());
    assert_eq!(parsed.compact(), berry::CompactFeatures::ALL);
    assert!(
      parsed
        .entries()
        .any(|entry| !entry.original_descriptors().is_empty())
    );
    if size >= 300 {
      let joined = parsed.entries().find_map(|entry| {
        let id = entry
          .dependency_overrides()
          .iter()
          .find_map(|item| item.target().as_virtual_id())?;
        Some(entry.virtuals().get(id.as_str())?.len())
      });
      assert_eq!(joined, Some(1), "generated virtual target must resolve");
    }
  }
}

#[test]
fn hydrated_edges_restore_the_standard_dependency_lists() {
  let _lock = TEST_LOCK.lock().unwrap();
  let profile = Profile::default();
  let target = Target::Entries(1_000);
  let standard = generate(4, target, &profile).0;
  let (compact, _, edges) = generate_compact_sparse_with_edges(4, target, &profile);
  let ordinary = berry::parse(&standard).unwrap();
  let compact = berry::ParseOptions::extended().parse(&compact).unwrap();
  assert_eq!(ordinary.remaining(), "");
  assert_eq!(compact.remaining(), "");
  let omitted = edges.values().map(Vec::len).sum::<usize>();
  assert!(
    omitted > 100,
    "fixture should omit substantial workspace edges"
  );
  assert!(
    compact.entries().any(|entry| entry
      .dependencies()
      .iter()
      .any(|dep| dep.range() == "workspace:*")),
    "fixture should retain some written workspace edges"
  );
  assert_eq!(compact.__spills(), 0);
  let hydrated = compact.with_workspace_edges_using(&edges).unwrap();
  // Match by package name and version; workspace paths may be disambiguated
  // when names in different scopes share the same generated basename.
  let deps = |lockfile: &berry::Lockfile<'_>| {
    let mut list = lockfile
      .entries()
      .map(|entry| {
        (
          entry
            .descriptors()
            .first()
            .unwrap()
            .ident()
            .as_str()
            .to_owned(),
          entry.version().map(str::to_owned),
          entry
            .dependencies()
            .iter()
            .map(|d| d.to_string())
            .collect::<Vec<_>>(),
        )
      })
      .collect::<Vec<_>>();
    list.sort();
    list
  };
  assert_eq!(deps(&ordinary), deps(&hydrated));
}

#[test]
fn large_compact_parses_without_spills_or_warmed_allocations() {
  let _lock = TEST_LOCK.lock().unwrap();
  let (compact, summary, edges) =
    generate_compact_sparse_with_edges(0x00BE_FF11, Target::Entries(27_000), &Profile::default());
  assert_eq!(summary.entries, 27_000);
  assert!(edges.values().map(Vec::len).sum::<usize>() > 10_000);
  let options = berry::ParseOptions::extended();
  let parallel = options.parse(&compact).unwrap();
  assert_eq!(parallel.remaining(), "");
  assert_eq!(parallel.__spills(), 0);
  assert!(parallel.entries().any(|entry| !entry.virtuals().is_empty()));
  drop(parallel);
  let pool = rayon::ThreadPoolBuilder::new()
    .num_threads(4)
    .build()
    .unwrap();
  pool.install(|| {
    let mut buffers = berry::Buffers::new();
    buffers = options
      .parse_with(&compact, &mut buffers)
      .unwrap()
      .into_buffers();
    ALLOCATIONS.store(0, Relaxed);
    let parsed = options.parse_with(&compact, &mut buffers).unwrap();
    let allocations = ALLOCATIONS.load(Relaxed);
    assert_eq!(parsed.remaining(), "");
    assert_eq!(parsed.len(), 27_000);
    assert_eq!(parsed.__spills(), 0);
    assert_eq!(allocations, 0, "warmed compact parse should not allocate");
    let hydrated = parsed.with_workspace_edges_using(&edges).unwrap();
    assert_eq!(hydrated.len(), 27_000);
  });
}
