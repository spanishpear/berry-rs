//! Restore compact resolutions without copying the original lockfile text.
//!
//! Workspace locators borrow a path descriptor. Registry locators are built
//! in reusable per-segment arenas, then joined into the lockfile's arena.
//! Only initialized entry rows are mutated; all other span tables stay put.

use crate::error::{Error, ErrorKind};
use crate::options::CompactFeatures;
use crate::pipeline::Segment;
use crate::scan::{EntryRec, MAX_INPUT_LEN, NameRange, Span, len32};
use crate::semver_range;
use crate::table::{ResolutionWindows, Slabs};

/// Whether a `workspace:` selector names a path rather than a version range.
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
  if !compact.workspace_resolutions() && !compact.npm_resolutions() {
    return Ok(());
  }
  for segment in segments.iter_mut() {
    segment.arena.clear();
  }
  if let Some(error) = derive_segments(src, compact, segments, slabs.resolution_windows()) {
    return Err(error);
  }

  let base = src.len().saturating_add(1);
  let total = segments
    .iter()
    .fold(0usize, |total, seg| total.saturating_add(seg.arena.len()));
  arena.clear();
  if total == 0 {
    return Ok(());
  }
  checked_end(base, total, 0)?;
  // `reserve` takes an amount beyond the current length, not capacity.
  // Clearing preserves capacity, so an equally sized next parse allocates nothing.
  arena.reserve(total);
  for segment in segments {
    if segment.arena.is_empty() {
      continue;
    }
    let shift = len32(arena.len());
    if shift != 0 {
      for rec in slabs.entries_mut(&mut segment.tabs) {
        if rec.resolution != Span::NONE && rec.resolution.start as usize > src.len() {
          rec.resolution.start += shift;
        }
      }
    }
    arena.push_str(&segment.arena);
    segment.arena.clear();
  }
  Ok(())
}

/// Keep source-order error selection regardless of which worker finishes first.
fn derive_segments(
  src: &str,
  compact: CompactFeatures,
  segments: &mut [Segment],
  windows: ResolutionWindows<'_>,
) -> Option<Error> {
  match segments {
    [] => None,
    [segment] => {
      let (entries, descs) = windows.rows(&mut segment.tabs);
      derive_entries(src, compact, entries, descs, &mut segment.arena).err()
    }
    _ => {
      let (left, right) = segments.split_at_mut(segments.len() / 2);
      let (lw, rw) = windows.split_at(&right[0].tabs);
      let (left_error, right_error) = rayon::join(
        || derive_segments(src, compact, left, lw),
        || derive_segments(src, compact, right, rw),
      );
      left_error.or(right_error)
    }
  }
}

fn derive_entries(
  src: &str,
  compact: CompactFeatures,
  entries: &mut [EntryRec],
  descs: &[NameRange],
  arena: &mut String,
) -> Result<(), Error> {
  let base = src.len().saturating_add(1);
  for rec in entries {
    if rec.resolution != Span::NONE {
      continue;
    }
    let key = descs
      .get(rec.descs.0 as usize..rec.descs.1 as usize)
      .unwrap_or(&[]);
    let offset = key.first().map_or(0, |d| d.name.start as usize);
    let underivable = || Error::new(ErrorKind::UnderivableResolution, offset);
    if key
      .iter()
      .any(|d| d.range.get_src(src).starts_with("workspace:"))
    {
      if compact.workspace_resolutions() {
        let descriptor = key
          .iter()
          .find(|d| {
            d.range
              .get_src(src)
              .strip_prefix("workspace:")
              .is_some_and(is_workspace_path)
          })
          .ok_or_else(underivable)?;
        rec.resolution = Span::new(
          descriptor.name.start as usize,
          (descriptor.range.start + descriptor.range.len) as usize,
        );
      }
    } else if compact.npm_resolutions() {
      let (Some(first), Some(version)) = (key.first(), rec.version.opt_src(src)) else {
        return Err(underivable());
      };
      let name = first.name.get_src(src);
      let start = arena.len();
      let end = start
        .saturating_add(name.len())
        .saturating_add(5)
        .saturating_add(version.len());
      checked_end(base, end, offset)?;
      arena.push_str(name);
      arena.push_str("@npm:");
      arena.push_str(version);
      rec.resolution = Span::new(base + start, base + end);
    }
  }
  Ok(())
}

/// Check the virtual address space before any synthetic text is appended.
fn checked_end(base: usize, len: usize, offset: usize) -> Result<(), Error> {
  if base.saturating_add(len) > MAX_INPUT_LEN {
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
    let resolution = lf.entry(0).unwrap().resolution().unwrap();
    assert_eq!(resolution, "@scope/app@workspace:packages/app");
    let start = src.find(resolution).unwrap();
    assert_eq!(resolution.as_ptr(), src[start..].as_ptr());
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
    let first = lf.entry(0).unwrap();
    assert_eq!(first.resolution(), Some("@scope/pkg@npm:1.2.3-beta+build"));
    assert_eq!(
      first.resolution_locator().unwrap().ident().as_str(),
      "@scope/pkg"
    );
    assert_eq!(lf.entry(1).unwrap().resolution(), Some("other@npm:written"));
    assert_eq!(first.resolution().unwrap().as_ptr(), lf.arena.as_ptr());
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
      assert_eq!(lf.entry(0).unwrap().resolution(), None);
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
      lf.entry(0).unwrap().resolution(),
      Some("app@workspace:packages/app")
    );
    assert_eq!(lf.entry(1).unwrap().resolution(), Some("pkg@patch:written"));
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
      lf.entry(0).unwrap().resolution(),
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
      assert!(buffers.segs.iter().all(|seg| seg.arena.is_empty()));
      let lf = ParseOptions::extended()
        .parse_with(&good, &mut buffers)
        .unwrap();
      assert_eq!(lf.entry(0).unwrap().resolution(), Some("pkg@npm:1"));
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
    assert!(checked_end(MAX_INPUT_LEN, 0, 7).is_ok());
    for (base, len) in [
      (MAX_INPUT_LEN, 1),
      (MAX_INPUT_LEN - 3, 4),
      (usize::MAX, 1),
      (1, usize::MAX),
    ] {
      let error = checked_end(base, len, 7).unwrap_err();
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
    let mut segments = Vec::new();
    let run = crate::pipeline::run(
      &src,
      &mut slabs,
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
    let text = crate::scan::Text::new(&src, &arena);
    for segment in &segments[..run.used] {
      for rec in slabs.entries(&segment.tabs) {
        assert_eq!(rec.resolution.get(text), "pkg@npm:1");
      }
    }
  }
}
