//! Restore compact resolutions without copying the original lockfile text.
//!
//! Workspace locators borrow an existing path descriptor in place. Registry
//! locators are measured in parallel across segments from cached span lengths,
//! reserved once in the lockfile's shared arena, and written directly into
//! disjoint slices of `arena` at their final virtual [`Span`] offsets with
//! zero intermediate `String` allocations, reallocations, or sequential shifts.

use crate::error::{Error, ErrorKind};
use crate::options::CompactFeatures;
use crate::pipeline::Segment;
use crate::record::{ArenaLen, ByteOffset, EntryRec, MAX_INPUT_LEN, NameRange, ResProto, Span};
use crate::semver_range;
use crate::table::{EntryRowWindows, Slabs};
use core::mem::MaybeUninit;

/// Byte length of the `"workspace:"` protocol prefix.
const WORKSPACE_PREFIX_LEN: usize = "workspace:".len();

/// Byte length of the `"@npm:"` synthetic resolution separator.
const NPM_PROTOCOL_LEN: usize = "@npm:".len();

/// Below this synthetic byte volume (or on a single-thread pool), materialize
/// `npmResolutions` sequentially without spawning a second Rayon fork-join wave.
const PARALLEL_WRITE_MIN_BYTES: usize = 16 * 1024;

/// Whether a `workspace:` selector names a path rather than a version range.
#[inline]
pub fn is_workspace_path(selector: &str) -> bool {
  selector.contains('/')
    || selector == "."
    || (selector != "^" && selector != "~" && !semver_range::is_valid_range(selector))
}

/// Derive missing resolutions, preserving existing ones and source ownership.
pub fn resolutions(
  src: &str,
  compact: CompactFeatures,
  slabs: &mut Slabs,
  segments: &mut [Segment],
  arena: &mut String,
) -> Result<(), Error> {
  arena.clear();
  if !compact.workspace_resolutions() && !compact.npm_resolutions() {
    for seg in segments {
      seg.derived = ArenaLen::ZERO;
    }
    return Ok(());
  }

  let base = src.len().saturating_add(1);
  let pass1_err = measure_segments(src, compact, segments, slabs.descs_windows());
  let total = segments
    .iter()
    .fold(ArenaLen::ZERO, |acc, seg| acc.saturating_add(seg.derived));

  if let Some(error) = pass1_err {
    if checked_end(base, total, 0).is_err() {
      return Err(first_sequential_error(src, compact, slabs, segments, base).unwrap_or(error));
    }
    return Err(error);
  }

  if total.is_empty() {
    return Ok(());
  }
  if checked_end(base, total, 0).is_err() {
    return Err(
      first_sequential_error(src, compact, slabs, segments, base)
        .unwrap_or_else(|| Error::new(ErrorKind::InputTooLarge, 0)),
    );
  }

  let total_bytes = total.as_usize();
  arena.reserve(total_bytes);
  if total_bytes <= PARALLEL_WRITE_MIN_BYTES || rayon::current_num_threads() <= 1 {
    for seg in segments {
      if seg.derived.is_empty() {
        continue;
      }
      let (entries, descs) = slabs.entries_and_descs_mut(&mut seg.tabs);
      write_entries_sequential(src, entries, descs, base, arena);
    }
    assert_eq!(
      arena.len(),
      total_bytes,
      "derived arena byte count mismatch"
    );
    return Ok(());
  }

  // SAFETY: `write_segments` partitions `&mut spare[..total_bytes]` exhaustively by
  // each segment's exact `derived` byte count, `write_entries` asserts
  // `pos == out.len()` before returning, and every byte written comes from
  // validated `&str` slices of `src` plus ASCII `b"@npm:"`. If anything
  // panicked before `set_len`, `vec.len()` remains `0`.
  unsafe {
    let vec = arena.as_mut_vec();
    write_segments(
      src,
      segments,
      slabs.descs_windows(),
      base,
      0,
      &mut vec.spare_capacity_mut()[..total_bytes],
    );
    vec.set_len(total_bytes);
  }
  Ok(())
}

/// Resolve workspace locators, validate registry entries, and compute exact
/// synthetic byte counts per segment while keeping earliest error order.
fn measure_segments(
  src: &str,
  compact: CompactFeatures,
  segments: &mut [Segment],
  windows: EntryRowWindows<'_>,
) -> Option<Error> {
  match segments {
    [] => None,
    [segment] => {
      let (entries, descs) = windows.rows(&mut segment.tabs);
      match measure_entries(src, compact, entries, descs) {
        Ok(len) => {
          segment.derived = len;
          None
        }
        Err((partial, err)) => {
          segment.derived = partial;
          Some(err)
        }
      }
    }
    _ => {
      let (left, right) = segments.split_at_mut(segments.len() / 2);
      let (lw, rw) = windows.split_at(&right[0].tabs);
      let (left_error, right_error) = rayon::join(
        || measure_segments(src, compact, left, lw),
        || measure_segments(src, compact, right, rw),
      );
      left_error.or(right_error)
    }
  }
}

/// Derivation action required for a single lockfile entry.
enum EntryAction {
  /// Entry already carries `resolution:` or requires no derivation under `compact`.
  Skip,
  /// Assign this zero-copy workspace locator span into `rec.resolution`.
  Workspace(Span),
  /// Reserve and materialize `bytes` of synthetic `@npm:<version>` text.
  Npm(usize),
}

/// Single source of truth classifying one entry's compact resolution action.
#[inline]
fn classify_entry(
  src: &str,
  compact: CompactFeatures,
  rec: &EntryRec,
  descs: &[NameRange],
) -> Result<(EntryAction, ByteOffset), Error> {
  if rec.resolution != Span::NONE {
    return Ok((EntryAction::Skip, ByteOffset::ZERO));
  }
  let key = rec.descs.slice(descs);
  let offset = key.first().map_or(ByteOffset::ZERO, |d| d.name.start);
  if has_workspace_descriptor(src, key) {
    if !compact.workspace_resolutions() {
      return Ok((EntryAction::Skip, offset));
    }
    let descriptor = find_workspace_path_descriptor(src, key)
      .ok_or_else(|| Error::new(ErrorKind::UnderivableResolution, offset.as_usize()))?;
    let span = Span::new(
      descriptor.name.start.as_usize(),
      descriptor.range.end_usize(),
    );
    return Ok((EntryAction::Workspace(span), offset));
  }
  if compact.npm_resolutions() {
    let (Some(first), true) = (key.first(), rec.version != Span::NONE) else {
      return Err(Error::new(
        ErrorKind::UnderivableResolution,
        offset.as_usize(),
      ));
    };
    let entry_bytes = first
      .name
      .len
      .as_usize()
      .saturating_add(NPM_PROTOCOL_LEN)
      .saturating_add(rec.version.len.as_usize());
    return Ok((EntryAction::Npm(entry_bytes), offset));
  }
  Ok((EntryAction::Skip, offset))
}

/// Measure synthetic `npmResolutions` byte volume for one segment, assigning
/// zero-copy `workspaceResolutions` spans in place and marking `npmResolutions`
/// entries with [`Span::PENDING_NPM`] so the write pass never re-classifies.
fn measure_entries(
  src: &str,
  compact: CompactFeatures,
  entries: &mut [EntryRec],
  descs: &[NameRange],
) -> Result<ArenaLen, (ArenaLen, Error)> {
  let mut derived = ArenaLen::ZERO;
  for rec in entries {
    match classify_entry(src, compact, rec, descs) {
      Ok((EntryAction::Skip, _)) => {}
      Ok((EntryAction::Workspace(span), _)) => {
        rec.resolution = span;
        rec.flags.set_res_proto(ResProto::Workspace);
      }
      Ok((EntryAction::Npm(bytes), _)) => {
        rec.resolution = Span::PENDING_NPM;
        rec.flags.set_res_proto(ResProto::Npm);
        derived = derived.saturating_add_bytes(bytes);
      }
      Err(err) => return Err((derived, err)),
    }
  }
  Ok(derived)
}

/// Sequential fast path for small arenas or single-threaded pools.
fn write_entries_sequential(
  src: &str,
  entries: &mut [EntryRec],
  descs: &[NameRange],
  base: usize,
  arena: &mut String,
) {
  for rec in entries {
    if rec.resolution != Span::PENDING_NPM {
      continue;
    }
    let name = rec.descs.slice(descs)[0].name.get_src(src);
    let version = rec.version.get_src(src);
    let start = arena.len();
    arena.push_str(name);
    arena.push_str("@npm:");
    arena.push_str(version);
    rec.resolution = Span::new(base + start, base + arena.len());
  }
}

/// Parallel Pass 2: materialize `name + "@npm:" + version` directly into each
/// non-empty segment's disjoint slice of `arena`, pruning zero-byte subtrees.
fn write_segments(
  src: &str,
  segments: &mut [Segment],
  windows: EntryRowWindows<'_>,
  base: usize,
  arena_offset: usize,
  out: &mut [MaybeUninit<u8>],
) {
  if out.is_empty() {
    return;
  }
  match segments {
    [] => unreachable!(),
    [segment] => {
      let (entries, descs) = windows.rows(&mut segment.tabs);
      write_entries(src, entries, descs, base + arena_offset, out);
    }
    _ => {
      let (left, right) = segments.split_at_mut(segments.len() / 2);
      let left_len = left
        .iter()
        .fold(0usize, |acc, seg| acc + seg.derived.as_usize());
      let (left_out, right_out) = out.split_at_mut(left_len);
      let (lw, rw) = windows.split_at(&right[0].tabs);
      match (left_out.is_empty(), right_out.is_empty()) {
        (true, false) => write_segments(src, right, rw, base, arena_offset, right_out),
        (false, true) => write_segments(src, left, lw, base, arena_offset, left_out),
        (false, false) => {
          rayon::join(
            || write_segments(src, left, lw, base, arena_offset, left_out),
            || {
              write_segments(src, right, rw, base, arena_offset + left_len, right_out);
            },
          );
        }
        (true, true) => unreachable!(),
      }
    }
  }
}

/// Materialize [`Span::PENDING_NPM`] entries for one segment into `out`.
fn write_entries(
  src: &str,
  entries: &mut [EntryRec],
  descs: &[NameRange],
  seg_base: usize,
  out: &mut [MaybeUninit<u8>],
) {
  let mut pos = 0usize;
  for rec in entries {
    if rec.resolution != Span::PENDING_NPM {
      continue;
    }
    let name = rec.descs.slice(descs)[0].name.get_src(src).as_bytes();
    let version = rec.version.get_src(src).as_bytes();
    let start = pos;
    put_bytes(out, &mut pos, name);
    put_bytes(out, &mut pos, b"@npm:");
    put_bytes(out, &mut pos, version);
    rec.resolution = Span::new(seg_base + start, seg_base + pos);
  }
  assert_eq!(pos, out.len(), "segment derived byte count mismatch");
}

/// Copy `bytes` into `out[*pos..*pos + bytes.len()]` and advance `*pos`.
#[inline]
fn put_bytes(out: &mut [MaybeUninit<u8>], pos: &mut usize, bytes: &[u8]) {
  let end = *pos + bytes.len();
  let dst = &mut out[*pos..end];
  // SAFETY: `bytes` and `dst` both have length `bytes.len()`, `MaybeUninit<u8>`
  // has layout identical to `u8`, and `bytes` borrows immutable `src` or
  // `'static` `b"@npm:"` disjoint from `out`.
  unsafe {
    core::ptr::copy_nonoverlapping(bytes.as_ptr(), dst.as_mut_ptr().cast::<u8>(), bytes.len());
  }
  *pos = end;
}

/// Return `true` when any descriptor range begins with `"workspace:"`,
/// rejecting shorter ranges from cached [`NameRange`] lengths without touching `src`.
#[inline]
fn has_workspace_descriptor(src: &str, key: &[NameRange]) -> bool {
  let bytes = src.as_bytes();
  key.iter().any(|d| {
    d.range.len.as_usize() >= WORKSPACE_PREFIX_LEN
      && bytes[d.range.start.as_usize()..].starts_with(b"workspace:")
  })
}

/// Locate the first `workspace:` descriptor whose selector names a workspace path.
#[inline]
fn find_workspace_path_descriptor<'a>(src: &str, key: &'a [NameRange]) -> Option<&'a NameRange> {
  key.iter().find(|d| {
    d.range.len.as_usize() > WORKSPACE_PREFIX_LEN
      && d
        .range
        .get_src(src)
        .strip_prefix("workspace:")
        .is_some_and(is_workspace_path)
  })
}

/// Cold sequential replay used only when total derived bytes exceed `MAX_INPUT_LEN`
/// to report the exact earliest source-order `InputTooLarge` or `UnderivableResolution` offset.
#[cold]
fn first_sequential_error(
  src: &str,
  compact: CompactFeatures,
  slabs: &mut Slabs,
  segments: &mut [Segment],
  base: usize,
) -> Option<Error> {
  let mut cursor = ArenaLen::ZERO;
  for seg in segments {
    let (entries, descs) = slabs.entries_and_descs_mut(&mut seg.tabs);
    for rec in entries {
      if rec.resolution == Span::PENDING_NPM {
        rec.resolution = Span::NONE;
        rec.flags.set_res_proto(ResProto::Unset);
      }
      match classify_entry(src, compact, rec, descs) {
        Ok((EntryAction::Skip | EntryAction::Workspace(_), _)) => {}
        Ok((EntryAction::Npm(bytes), offset)) => {
          cursor = cursor.saturating_add_bytes(bytes);
          if let Err(err) = checked_end(base, cursor, offset.as_usize()) {
            return Some(err);
          }
        }
        Err(err) => return Some(err),
      }
    }
  }
  None
}

/// Check the virtual address space before any synthetic text is appended.
#[inline]
fn checked_end(base: usize, len: ArenaLen, offset: usize) -> Result<(), Error> {
  if base.saturating_add(len.as_usize()) > MAX_INPUT_LEN {
    Err(Error::new(ErrorKind::InputTooLarge, offset))
  } else {
    Ok(())
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::lockfile::Source;
  use crate::pipeline::Plan;
  use crate::{Buffers, Lockfile, ParseOptions};

  const HEADER: &str = "# This file is generated by running \"yarn install\" inside your project.\n# Manual changes might be lost - proceed with caution!\n\n__metadata:\n  version: 8\n  cacheKey: 10\n  instanceGraph: 1\n";

  fn source(features: &str, body: &str) -> String {
    format!("{HEADER}  compactLockfile: {features}\n\n{body}")
  }

  fn parse_plan<'a>(src: &'a str, plan: Plan<'_>) -> Result<Lockfile<'a>, Error> {
    Lockfile::parse(
      Source::Borrowed(src),
      &mut Buffers::new(),
      plan,
      ParseOptions::extended(),
    )
  }

  #[test]
  fn workspace_paths_exclude_ranges_and_special_selectors() {
    for selector in [
      "*",
      "^",
      "~",
      "1",
      "1.2",
      "1.2.3",
      "^1.2",
      "~> 2",
      ">=1.2.3 <2",
      "1.0.0 - 2.0.0",
      "1 || 2",
      "1.2.3-beta+build.03",
      "",
      "  ",
    ] {
      assert!(!is_workspace_path(selector), "{selector:?}");
    }
    for path in [
      ".",
      "..",
      "./app",
      "../app",
      "packages/app",
      "@scope/app",
      "app",
      "1.02",
      "1.2.3.4",
    ] {
      assert!(is_workspace_path(path), "{path:?}");
    }
  }

  #[test]
  fn workspace_resolution_borrows_the_first_path_descriptor() {
    let src = source(
      "workspaceResolutions",
      concat!(
        "\"@scope/app@workspace:^, @scope/app@workspace:packages/app, @scope/app@workspace:other\":\n",
        "  version: 1.0.0\n",
      ),
    );
    let lf = ParseOptions::extended().parse(&src).unwrap();
    let resolution = lf
      .entry(crate::EntryId::new(0))
      .unwrap()
      .resolution()
      .unwrap();
    assert_eq!(resolution.raw(), "@scope/app@workspace:packages/app");
    let start = src.find(resolution.raw()).unwrap();
    assert_eq!(resolution.raw().as_ptr(), src[start..].as_ptr());
    assert_eq!(lf.source().as_ptr(), src.as_ptr());
    assert_eq!(lf.source(), src);
    assert_eq!(lf.remaining(), "");
    assert_eq!(lf.arena, "");
    assert_eq!(lf.__spills(), 0);
  }

  #[test]
  fn npm_resolutions_borrow_arena_without_changing_original_text() {
    let src = source(
      "npmResolutions",
      concat!(
        "\"@scope/pkg@npm:^1\":\n  version: \"1.2.3-beta+build\"\n\n",
        "\"other@npm:2\":\n  version: 2\n  resolution: \"other@npm:written\"\n",
      ),
    );
    let lf = ParseOptions::extended()
      .parse_bytes(src.as_bytes())
      .unwrap();
    let first = lf.entry(crate::EntryId::new(0)).unwrap();
    assert_eq!(
      first.resolution().map(crate::ResolutionView::raw),
      Some("@scope/pkg@npm:1.2.3-beta+build")
    );
    assert_eq!(
      first
        .resolution()
        .unwrap()
        .locator()
        .unwrap()
        .ident()
        .as_str(),
      "@scope/pkg"
    );
    assert_eq!(
      lf.entry(crate::EntryId::new(1))
        .unwrap()
        .resolution()
        .map(crate::ResolutionView::raw),
      Some("other@npm:written")
    );
    assert_eq!(
      first.resolution().unwrap().raw().as_ptr(),
      lf.arena.as_ptr()
    );
    assert_eq!(lf.source().as_ptr(), src.as_ptr());
    assert_eq!(lf.source(), src);
    assert_eq!(lf.entries_end(), src.len());
    assert_eq!(lf.remaining(), "");
    assert_eq!(lf.__spills(), 0);
  }

  #[test]
  fn flags_are_independent_and_existing_resolutions_win() {
    let workspace = "app@workspace:^:\n  version: 1\n\n";
    let npm = "pkg@npm:1:\n\n";
    for (features, body) in [
      ("npmResolutions", workspace),
      ("workspaceResolutions", npm),
      ("workspaceEdges", npm),
    ] {
      let src = source(features, body);
      let lf = ParseOptions::extended().parse(&src).unwrap();
      assert_eq!(lf.entry(crate::EntryId::new(0)).unwrap().resolution(), None);
      assert_eq!(lf.arena, "");
    }
    let src = source(
      "workspaceResolutions, npmResolutions",
      concat!(
        "app@workspace:^:\n  resolution: \"app@workspace:packages/app\"\n\n",
        "pkg@npm:1:\n  resolution: \"pkg@patch:written\"\n",
      ),
    );
    let lf = ParseOptions::extended().parse(&src).unwrap();
    assert_eq!(
      lf.entry(crate::EntryId::new(0))
        .unwrap()
        .resolution()
        .map(crate::ResolutionView::raw),
      Some("app@workspace:packages/app")
    );
    assert_eq!(
      lf.entry(crate::EntryId::new(1))
        .unwrap()
        .resolution()
        .map(crate::ResolutionView::raw),
      Some("pkg@patch:written")
    );
    assert_eq!(lf.arena, "");
  }

  #[test]
  fn owned_sources_and_unparsed_tails_stay_unchanged() {
    let src = source(
      "npmResolutions",
      "\"@scope/café@npm:^1\":\n  version: \"1.0.0-β\"\n\nunparsed tail\n",
    );
    let original_pointer = src.as_ptr();
    let lf = Lockfile::parse(
      Source::Owned(src.clone()),
      &mut Buffers::new(),
      Plan::Auto,
      ParseOptions::extended(),
    )
    .unwrap();
    assert_eq!(
      lf.entry(crate::EntryId::new(0))
        .unwrap()
        .resolution()
        .map(crate::ResolutionView::raw),
      Some("@scope/café@npm:1.0.0-β")
    );
    assert_eq!(lf.source(), src);
    assert_eq!(lf.remaining(), "unparsed tail\n");
    let lf = Lockfile::parse(
      Source::Owned(src),
      &mut Buffers::new(),
      Plan::Auto,
      ParseOptions::extended(),
    )
    .unwrap();
    assert_eq!(lf.source().as_ptr(), original_pointer);
    let buffers = lf.into_buffers();
    assert_eq!(buffers.text.len(), 0);
    assert!(buffers.text.capacity() > 0);
    assert_eq!(buffers.arena.len(), 0);
    assert!(buffers.arena.capacity() > 0);
  }

  #[test]
  fn derivation_errors_are_located_and_buffers_recover() {
    let good = source("npmResolutions", "pkg@npm:1:\n  version: 1\n");
    let mut buffers = Buffers::new();
    buffers = ParseOptions::extended()
      .parse_with(&good, &mut buffers)
      .unwrap()
      .into_buffers();
    for (features, body, name) in [
      ("npmResolutions", "pkg@npm:1:\n", "pkg"),
      (
        "npmResolutions",
        "pkg@npm:1:\n  version: 1\n\nmissing@npm:2:\n",
        "missing",
      ),
      (
        "workspaceResolutions",
        "app@workspace:^:\n  version: 1\n",
        "app",
      ),
      (
        "workspaceResolutions, npmResolutions",
        "\"app@npm:1, app@workspace:^\":\n  version: 1\n",
        "app",
      ),
    ] {
      let bad = source(features, body);
      let error = ParseOptions::extended()
        .parse_with(&bad, &mut buffers)
        .unwrap_err();
      assert_eq!(error.kind(), ErrorKind::UnderivableResolution);
      assert_eq!(error.offset(), bad.find(name).unwrap());
      assert_eq!(buffers.arena, "");
      assert!(buffers.segs.iter().all(|seg| seg.derived.is_empty()));
      let lf = ParseOptions::extended()
        .parse_with(&good, &mut buffers)
        .unwrap();
      assert_eq!(
        lf.entry(crate::EntryId::new(0))
          .unwrap()
          .resolution()
          .map(crate::ResolutionView::raw),
        Some("pkg@npm:1")
      );
      buffers = lf.into_buffers();
    }
  }

  #[test]
  fn chunk_splits_rebase_synthetic_spans_and_choose_earliest_error() {
    let src = source(
      "workspaceResolutions, npmResolutions",
      concat!(
        "one@npm:1:\n  version: 1\n\n",
        "\"app@workspace:*, app@workspace:.\":\n\n",
        "two@npm:2:\n  version: 2\n\n",
        "three@npm:3:\n  version: 3\n",
      ),
    );
    for threads in [1, 2, 4] {
      let pool = rayon::ThreadPoolBuilder::new()
        .num_threads(threads)
        .build()
        .unwrap();
      pool.install(|| {
        for split in 0..=src.len() {
          let lf = parse_plan(&src, Plan::Starts(&[split])).unwrap();
          let resolutions: Vec<_> = lf
            .entries()
            .map(|entry| entry.resolution().unwrap())
            .collect();
          assert_eq!(
            resolutions,
            ["one@npm:1", "app@workspace:.", "two@npm:2", "three@npm:3"]
          );
          assert_eq!(lf.source(), src);
          assert_eq!(lf.remaining(), "");
        }
        let bad = source("npmResolutions", "first@npm:1:\n\nsecond@npm:2:\n");
        let error = parse_plan(&bad, Plan::Target(1)).unwrap_err();
        assert_eq!(error.kind(), ErrorKind::UnderivableResolution);
        assert_eq!(error.offset(), bad.find("first@").unwrap());
      });
    }
  }

  #[test]
  fn address_bounds_include_the_separator_without_overflow() {
    assert!(checked_end(MAX_INPUT_LEN, ArenaLen::ZERO, 7).is_ok());
    for (base, len) in [
      (MAX_INPUT_LEN, 1),
      (MAX_INPUT_LEN - 3, 4),
      (usize::MAX, 1),
      (1, usize::MAX),
    ] {
      let error = checked_end(base, ArenaLen::ZERO.saturating_add_bytes(len), 7).unwrap_err();
      assert_eq!(error.kind(), ErrorKind::InputTooLarge);
      assert_eq!(error.offset(), 7);
    }
    assert_eq!(std::mem::size_of::<Span>(), 8);
  }

  #[test]
  fn preexisting_scan_spills_do_not_grow_during_derivation() {
    let mut body = String::new();
    for _ in 0..100 {
      body.push_str("pkg@1:\n  version: 1\n\n");
    }
    let src = source("npmResolutions", &body);
    let mut slabs = Slabs::default();
    let mut span_slab = crate::table::SpanSlab::default();
    let mut segments = Vec::new();
    let run = crate::pipeline::run(
      &src,
      &mut slabs,
      &mut span_slab,
      &mut segments,
      Plan::Target(usize::MAX),
      ParseOptions::extended(),
    )
    .unwrap();
    let spills: usize = segments.iter().map(|seg| seg.tabs.spills()).sum();
    assert!(spills > 0);
    let mut arena = String::new();
    resolutions(
      &src,
      run.pre.compact,
      &mut slabs,
      &mut segments[..run.used],
      &mut arena,
    )
    .unwrap();
    assert_eq!(
      segments.iter().map(|seg| seg.tabs.spills()).sum::<usize>(),
      spills
    );
    let text = crate::record::Text::new(&src, &arena);
    for segment in &segments[..run.used] {
      for rec in slabs.entries(&segment.tabs) {
        assert_eq!(rec.resolution.get(text), "pkg@npm:1");
      }
    }
  }

  #[test]
  fn sequential_overflow_replay_preserves_explicit_workspace_resolutions() {
    let src = source(
      "workspaceResolutions, npmResolutions",
      "\"app@workspace:^\":\n  resolution: \"app@workspace:packages/app\"\n\npkg@npm:1:\n  version: 1.0.0\n",
    );
    let mut buffers = Buffers::new();
    let run = crate::pipeline::run(
      &src,
      &mut buffers.slabs,
      &mut buffers.span_slab,
      &mut buffers.segs,
      Plan::Auto,
      ParseOptions::extended(),
    )
    .unwrap();
    let near_limit_base = MAX_INPUT_LEN - 4;
    let err = first_sequential_error(
      &src,
      run.pre.compact,
      &mut buffers.slabs,
      &mut buffers.segs[..run.used],
      near_limit_base,
    )
    .unwrap();
    assert_eq!(err.kind(), ErrorKind::InputTooLarge);
  }
}
