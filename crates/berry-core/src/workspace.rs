//! Restore compact workspace dependency edges from an injected source.
//!
//! Planning completes before any rows change, so provider errors or conflicts
//! leave the lockfile untouched. Workspaces are planned in parallel worker
//! chunks that pool scratch buffers, and the final arena and segment dependency
//! updates commit deterministically in file order without cloning segment entry
//! slabs or allocating intermediate range vectors.

#[cfg(feature = "workspace-manifests")]
mod fs;
#[cfg(feature = "workspace-manifests")]
mod json;
#[cfg(test)]
mod tests;

#[cfg(feature = "workspace-manifests")]
pub use fs::FsWorkspaceManifests;
#[cfg(feature = "workspace-manifests")]
pub use json::WorkspaceManifestSource;

use crate::graph::WorkspacePath;
use crate::ident::Locator;
use crate::lockfile::Lockfile;
use crate::pipeline::Segment;
use crate::record::{
  ByteLen, ByteOffset, MAX_INPUT_LEN, NameRange, ResProto, RowIdx, RowRange, Span, Text,
};
use crate::table::{EntryRowWindows, Slabs};
use rayon::prelude::*;
use std::borrow::Borrow;
use std::collections::{BTreeMap, HashMap};
use std::fmt;
use std::hash::BuildHasher;
use std::io;
use std::path::{Path, PathBuf};

/// Failure while restoring workspace dependencies.
#[derive(Debug)]
#[non_exhaustive]
pub enum WorkspaceEdgesError {
  /// Reading a workspace manifest or injected source failed.
  Io {
    /// Path of the affected workspace manifest.
    path: PathBuf,
    /// The underlying I/O error.
    source: io::Error,
  },
  /// A manifest or injected workspace edge is malformed.
  Manifest {
    /// Path of the affected workspace manifest.
    path: PathBuf,
    /// Explanation of the invalid input.
    detail: String,
  },
  /// A restored edge duplicates a dependency already in the lockfile.
  Conflict {
    /// Path of the affected workspace manifest.
    path: PathBuf,
    /// Name of the duplicate dependency.
    name: String,
  },
  /// The original source and synthetic edges exceed the span offset limit.
  TooLarge,
}

impl WorkspaceEdgesError {
  /// Path involved in this error, if one is available.
  #[must_use]
  pub fn path(&self) -> Option<&Path> {
    match self {
      Self::Io { path, .. } | Self::Manifest { path, .. } | Self::Conflict { path, .. } => {
        Some(path)
      }
      Self::TooLarge => None,
    }
  }
}

impl fmt::Display for WorkspaceEdgesError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Io { path, source } => write!(f, "{}: {source}", path.display()),
      Self::Manifest { path, detail } => write!(f, "{}: {detail}", path.display()),
      Self::Conflict { path, name } => {
        write!(
          f,
          "{}: dependency {name:?} is already written",
          path.display()
        )
      }
      Self::TooLarge => f.write_str("workspace edges exceed the lockfile span limit"),
    }
  }
}

impl std::error::Error for WorkspaceEdgesError {
  fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
    match self {
      Self::Io { source, .. } => Some(source),
      Self::Manifest { .. } | Self::Conflict { .. } | Self::TooLarge => None,
    }
  }
}

/// Zero-cost segment index within `Lockfile::segs[..used]`.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord)]
struct SegmentIdx(u32);

impl SegmentIdx {
  /// Wrap a segment index bounded by `u32::MAX`.
  #[inline]
  fn from_usize(index: usize) -> Self {
    Self(u32::try_from(index).expect("segment count fits in u32"))
  }

  /// Widen to `usize` for slice indexing.
  #[inline]
  const fn as_usize(self) -> usize {
    self.0 as usize
  }
}

/// Compact `(start, len)` byte slice within a worker staging string buffer.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct BufSpan {
  start: ByteOffset,
  len: ByteLen,
}

impl BufSpan {
  /// Append `text` onto `buf` and return its staging span if within [`MAX_INPUT_LEN`].
  #[inline]
  fn try_push_into(buf: &mut String, text: &str) -> Option<Self> {
    let start_usize = buf.len();
    let len_usize = text.len();
    let end_usize = start_usize.checked_add(len_usize)?;
    if end_usize > MAX_INPUT_LEN {
      return None;
    }
    let start = ByteOffset::from_usize(start_usize);
    let len = ByteLen::from_usize(len_usize);
    buf.push_str(text);
    Some(Self { start, len })
  }

  /// Read this span out of its owning staging buffer.
  #[inline]
  fn get(self, buf: &str) -> &str {
    let start = self.start.as_usize();
    &buf[start..start + self.len.as_usize()]
  }

  /// Translate this staging-buffer span into a virtual [`Span`] anchored at `chunk_arena_base`.
  #[inline]
  const fn to_arena_span(self, chunk_arena_base: ByteOffset) -> Span {
    let start = chunk_arena_base.as_usize() + self.start.as_usize();
    Span::new(start, start + self.len.as_usize())
  }
}

/// Collects borrowed workspace dependency names and ranges.
///
/// The sink keeps only the last range for each name. Validation happens after
/// collection, so an overwritten edge does not produce a spurious error.
/// Non-`workspace:` ranges remove earlier edges with the same name.
#[derive(Debug)]
pub struct WorkspaceEdgeSink<'a> {
  edges: &'a mut StagedEdges,
}

impl WorkspaceEdgeSink<'_> {
  /// Stage an edge without requiring the provider to allocate owned strings.
  ///
  /// The borrowed values need only live until this call returns. The sink
  /// copies names and workspace-prefixed values into reusable staging storage.
  pub fn push(&mut self, name: &str, range: &str) {
    if !range.starts_with("workspace:") {
      if !self.edges.rows.is_empty() {
        let bytes = &self.edges.bytes;
        self
          .edges
          .rows
          .retain(|edge| edge.name.len.as_usize() != name.len() || edge.name.get(bytes) != name);
      }
      return;
    }
    if self.edges.rows.capacity() == 0 {
      self.edges.rows.reserve(16);
      self.edges.bytes.reserve(256);
    }
    let Some(name_span) = BufSpan::try_push_into(&mut self.edges.bytes, name) else {
      self.edges.overflowed = true;
      return;
    };
    let Some(range_span) = BufSpan::try_push_into(&mut self.edges.bytes, range) else {
      self.edges.overflowed = true;
      return;
    };
    self.edges.rows.push(StagedEdge {
      name: name_span,
      range: range_span,
      before: RowIdx::ZERO,
    });
  }
}

/// Supplies workspace edges without requiring JSON or filesystem access.
///
/// Edges may be unsorted; the last occurrence of a name wins. Only values
/// starting with `workspace:` are restored. Implementations must be safe to
/// call concurrently for different workspaces.
pub trait WorkspaceEdgeSource: Sync {
  /// Name of the source for error reporting.
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    workspace.as_path().join("package.json")
  }

  /// Stream dependency names and ranges for one workspace into `sink`.
  ///
  /// Borrowed strings need only remain valid for the duration of each `push`.
  ///
  /// # Errors
  ///
  /// Return an error if the source cannot provide this workspace's edges.
  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError>;
}

/// Construct a not-found [`WorkspaceEdgesError::Io`] for an unmapped `workspace`.
fn missing(workspace: WorkspacePath<'_>) -> WorkspaceEdgesError {
  WorkspaceEdgesError::Io {
    path: workspace.as_path().join("package.json"),
    source: io::Error::new(io::ErrorKind::NotFound, "workspace edges not found"),
  }
}

/// Forward every `(name, range)` pair in `pairs` into `sink`.
fn collect_pairs<N: AsRef<str>, R: AsRef<str>>(pairs: &[(N, R)], sink: &mut WorkspaceEdgeSink<'_>) {
  for (name, range) in pairs {
    sink.push(name.as_ref(), range.as_ref());
  }
}

impl<K, N, R> WorkspaceEdgeSource for BTreeMap<K, Vec<(N, R)>>
where
  K: Borrow<str> + Ord + Sync,
  N: AsRef<str> + Sync,
  R: AsRef<str> + Sync,
{
  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError> {
    let edges = self
      .get(workspace.as_str())
      .ok_or_else(|| missing(workspace))?;
    collect_pairs(edges, sink);
    Ok(())
  }
}

impl<K, N, R> WorkspaceEdgeSource for BTreeMap<K, &[(N, R)]>
where
  K: Borrow<str> + Ord + Sync,
  N: AsRef<str> + Sync,
  R: AsRef<str> + Sync,
{
  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError> {
    let edges = self
      .get(workspace.as_str())
      .ok_or_else(|| missing(workspace))?;
    collect_pairs(edges, sink);
    Ok(())
  }
}

impl<K, N, R, S> WorkspaceEdgeSource for HashMap<K, Vec<(N, R)>, S>
where
  K: Borrow<str> + Eq + std::hash::Hash + Sync,
  N: AsRef<str> + Sync,
  R: AsRef<str> + Sync,
  S: BuildHasher + Sync,
{
  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError> {
    let edges = self
      .get(workspace.as_str())
      .ok_or_else(|| missing(workspace))?;
    collect_pairs(edges, sink);
    Ok(())
  }
}

impl<K, N, R, S> WorkspaceEdgeSource for HashMap<K, &[(N, R)], S>
where
  K: Borrow<str> + Eq + std::hash::Hash + Sync,
  N: AsRef<str> + Sync,
  R: AsRef<str> + Sync,
  S: BuildHasher + Sync,
{
  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError> {
    let edges = self
      .get(workspace.as_str())
      .ok_or_else(|| missing(workspace))?;
    collect_pairs(edges, sink);
    Ok(())
  }
}

impl<F> WorkspaceEdgeSource for F
where
  F: for<'a> Fn(WorkspacePath<'a>) -> Result<Vec<(String, String)>, WorkspaceEdgesError> + Sync,
{
  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError> {
    for (name, range) in self(workspace)? {
      sink.push(&name, &range);
    }
    Ok(())
  }
}

/// One validated dependency edge staged inside a [`StagedEdges`] or [`ChunkPlan`] buffer.
#[derive(Clone, Copy, Debug)]
struct StagedEdge {
  name: BufSpan,
  range: BufSpan,
  /// Insertion index within the entry's existing lockfile `dependencies` slice.
  before: RowIdx,
}

/// Reusable per-worker scratch buffer for staging and deduplicating a single
/// workspace's dependency edges before appending survivors to a [`ChunkPlan`].
#[derive(Debug, Default)]
struct StagedEdges {
  bytes: String,
  rows: Vec<StagedEdge>,
  overflowed: bool,
}

impl StagedEdges {
  /// Reset staged rows and string storage while retaining allocated capacity.
  #[inline]
  fn clear(&mut self) {
    self.bytes.clear();
    self.rows.clear();
    self.overflowed = false;
  }

  /// Sort staged edges by dependency name and retain only the last-seen range
  /// for each duplicate name.
  fn finish(&mut self) {
    if self.rows.len() <= 1 {
      return;
    }
    let bytes = &self.bytes;
    self.rows.sort_unstable_by(|left, right| {
      left
        .name
        .get(bytes)
        .cmp(right.name.get(bytes))
        .then_with(|| right.name.start.cmp(&left.name.start))
    });
    self
      .rows
      .dedup_by(|left, right| left.name.get(bytes) == right.name.get(bytes));
  }
}

/// Consolidated planning output for a parallel chunk of workspaces, pooling all
/// string bytes and edge metadata into three contiguous allocations per chunk.
#[derive(Default)]
struct ChunkPlan {
  bytes: String,
  edges: Vec<StagedEdge>,
  entries: Vec<PlannedEntry>,
}

/// Segment-local entry address and staged edge slice within a [`ChunkPlan`].
#[derive(Clone, Copy)]
struct PlannedEntry {
  segment: SegmentIdx,
  /// Segment-local entry row index within `segments[segment]`.
  entry: RowIdx,
  edges: RowRange,
}

/// Planned workspace entry paired with its owning [`ChunkPlan`] and final virtual arena base.
#[derive(Clone, Copy)]
struct PlannedChunkEntry<'a> {
  arena_base: ByteOffset,
  chunk: &'a ChunkPlan,
  entry: PlannedEntry,
}

/// Discovered `workspace:` lockfile entry queued for manifest/edge planning.
struct WorkspaceItem<'l> {
  segment: SegmentIdx,
  /// Segment-local entry row index within `segments[segment]`.
  entry: RowIdx,
  path: &'l str,
}

/// Collect every `workspace:` entry across all lockfile segments in file order.
fn workspaces<'l>(segments: &[Segment], slabs: &Slabs, text: Text<'l>) -> Vec<WorkspaceItem<'l>> {
  let src_len = text.src.len();
  let mut items = Vec::with_capacity(64);
  for (segment, seg) in segments.iter().enumerate() {
    let segment = SegmentIdx::from_usize(segment);
    for (index, rec) in slabs.entries(&seg.tabs).iter().enumerate() {
      // Synthetic resolutions in `text.arena` come exclusively from `npmResolutions`
      // (`@npm:<version>`), never `workspace:` locators.
      if rec.flags.res_proto() == ResProto::Npm
        || rec.resolution.len.is_empty()
        || rec.resolution.start.as_usize() > src_len
      {
        continue;
      }
      let res = rec.resolution.get(text);
      if res.len() <= "@workspace:".len() {
        continue;
      }
      let Some(crate::ident::WorkspaceSelector::Path(path)) =
        Locator::from_resolution(res).and_then(|locator| locator.reference().workspace_selector())
      else {
        continue;
      };
      items.push(WorkspaceItem {
        segment,
        entry: RowIdx::from_usize(index),
        path: path.as_str(),
      });
    }
  }
  items
}

/// Check Yarn Berry's workspace dependency name and range syntax without
/// decoding UTF-8 codepoints on ASCII inputs.
#[inline]
fn is_valid_workspace_edge(name: &str, range: &str) -> bool {
  let nb = name.as_bytes();
  let Some((&first, &last)) = nb.first().zip(nb.last()) else {
    return false;
  };
  // Printable non-space ASCII endpoints (`'!'..='~'`) cannot be Unicode
  // whitespace; only fall back to `str::trim` for control, space, or UTF-8 edges.
  let ascii_non_space = |b: u8| (b'!'..=b'~').contains(&b);
  if (!ascii_non_space(first) || !ascii_non_space(last)) && name.trim() != name {
    return false;
  }
  if nb.iter().any(|&b| matches!(b, b':' | b'\n' | b'\r' | 0)) {
    return false;
  }
  !range
    .as_bytes()
    .iter()
    .any(|&b| matches!(b, b'\n' | b'\r' | 0))
}

/// Validate and merge one workspace's restored edges against its existing
/// lockfile dependencies, appending surviving edges into `out`.
fn plan_workspace_into<S: WorkspaceEdgeSource + ?Sized>(
  item: &WorkspaceItem<'_>,
  segments: &[Segment],
  slabs: &Slabs,
  text: Text<'_>,
  source: &S,
  scratch: &mut StagedEdges,
  out: &mut ChunkPlan,
) -> Result<(), WorkspaceEdgesError> {
  let seg = &segments[item.segment.as_usize()];
  let deps = slabs.deps(&seg.tabs);
  let rec = &slabs.entries(&seg.tabs)[item.entry.as_usize()];
  let workspace = WorkspacePath::new(item.path).map_err(|e| WorkspaceEdgesError::Manifest {
    path: PathBuf::from(item.path),
    detail: e.to_string(),
  })?;

  scratch.clear();
  source.collect_workspace_edges(workspace, &mut WorkspaceEdgeSink { edges: scratch })?;
  if scratch.overflowed {
    return Err(WorkspaceEdgesError::TooLarge);
  }
  scratch.finish();

  for edge in &scratch.rows {
    let name = edge.name.get(&scratch.bytes);
    let range = edge.range.get(&scratch.bytes);
    if !is_valid_workspace_edge(name, range) {
      return Err(WorkspaceEdgesError::Manifest {
        path: source.manifest_path(workspace),
        detail: format!("invalid workspace dependency {name:?}"),
      });
    }
  }
  if scratch.rows.is_empty() {
    return Ok(());
  }

  let written = rec.deps.slice(deps);
  let sorted = written
    .windows(2)
    .all(|pair| pair[0].name.get(text) < pair[1].name.get(text));
  let mut next = 0usize;
  for edge in &mut scratch.rows {
    let name = edge.name.get(&scratch.bytes);
    let before = if sorted {
      while written
        .get(next)
        .is_some_and(|row| row.name.get(text) < name)
      {
        next += 1;
      }
      next
    } else {
      written.len()
    };
    if written
      .get(before)
      .is_some_and(|row| row.name.get(text) == name)
      || (!sorted && written.iter().any(|row| row.name.get(text) == name))
    {
      return Err(WorkspaceEdgesError::Conflict {
        path: source.manifest_path(workspace),
        name: name.to_owned(),
      });
    }
    edge.before = RowIdx::from_usize(before);
  }

  let edge_start = out.edges.len();
  for edge in &scratch.rows {
    let name_span = BufSpan::try_push_into(&mut out.bytes, edge.name.get(&scratch.bytes))
      .ok_or(WorkspaceEdgesError::TooLarge)?;
    let range_span = BufSpan::try_push_into(&mut out.bytes, edge.range.get(&scratch.bytes))
      .ok_or(WorkspaceEdgesError::TooLarge)?;
    out.edges.push(StagedEdge {
      name: name_span,
      range: range_span,
      before: edge.before,
    });
  }
  out.entries.push(PlannedEntry {
    segment: item.segment,
    entry: item.entry,
    edges: RowRange::new(edge_start, out.edges.len()),
  });
  Ok(())
}

/// Plan a slice of workspaces sequentially using a single pooled [`StagedEdges`]
/// scratch buffer and [`ChunkPlan`] output.
fn plan_chunk<S: WorkspaceEdgeSource + ?Sized>(
  chunk: &[WorkspaceItem<'_>],
  segments: &[Segment],
  slabs: &Slabs,
  text: Text<'_>,
  source: &S,
) -> Result<ChunkPlan, WorkspaceEdgesError> {
  let mut scratch = StagedEdges::default();
  let mut out = ChunkPlan {
    bytes: String::with_capacity(chunk.len().saturating_mul(384)),
    edges: Vec::with_capacity(chunk.len().saturating_mul(12)),
    entries: Vec::with_capacity(chunk.len()),
  };
  for item in chunk {
    plan_workspace_into(item, segments, slabs, text, source, &mut scratch, &mut out)?;
  }
  Ok(out)
}

/// Walk `segments` alongside disjoint [`EntryRowWindows`], rebuilding touched
/// segments' dependency tables and mutating `rec.deps` in place.
fn hydrate_segments(
  segments: &mut [Segment],
  windows: EntryRowWindows<'_>,
  by_segment: &[Vec<PlannedChunkEntry<'_>>],
  parallel: bool,
) {
  match (segments, by_segment) {
    ([], _) | (_, []) => {}
    ([seg], [planned]) => {
      if !planned.is_empty() {
        hydrate_one_segment(seg, windows, planned);
      }
    }
    (segs, plans) => {
      let mid = segs.len() / 2;
      let (seg_l, seg_r) = segs.split_at_mut(mid);
      let (plan_l, plan_r) = plans.split_at(mid);
      let has_l = plan_l.iter().any(|p| !p.is_empty());
      let has_r = plan_r.iter().any(|p| !p.is_empty());
      if !has_l && !has_r {
        return;
      }
      let (win_l, win_r) = windows.split_at(&seg_r[0].tabs);
      match (has_l, has_r) {
        (true, false) => hydrate_segments(seg_l, win_l, plan_l, parallel),
        (false, true) => hydrate_segments(seg_r, win_r, plan_r, parallel),
        (true, true) if parallel => {
          rayon::join(
            || hydrate_segments(seg_l, win_l, plan_l, true),
            || hydrate_segments(seg_r, win_r, plan_r, true),
          );
        }
        (true, true) => {
          hydrate_segments(seg_l, win_l, plan_l, false);
          hydrate_segments(seg_r, win_r, plan_r, false);
        }
        (false, false) => unreachable!(),
      }
    }
  }
}

/// Rebuild one segment's dependency table by interleaving written dependencies
/// with planned workspace edges, updating `rec.deps` in place.
fn hydrate_one_segment(
  seg: &mut Segment,
  windows: EntryRowWindows<'_>,
  planned: &[PlannedChunkEntry<'_>],
) {
  let rebuilt = {
    let (entries, previous) = windows.rows(&mut seg.tabs);
    let added: usize = planned
      .iter()
      .map(|p| p.entry.edges.slice(&p.chunk.edges).len())
      .sum();
    let mut rebuilt = Vec::with_capacity(previous.len() + added);
    let mut cursor = 0usize;

    for (index, rec) in entries.iter_mut().enumerate() {
      let written = rec.deps.slice(previous);
      let start = rebuilt.len();
      if planned
        .get(cursor)
        .is_some_and(|p| p.entry.entry.as_usize() == index)
      {
        let item = planned[cursor];
        cursor += 1;
        let mut written_at = 0usize;
        for edge in item.entry.edges.slice(&item.chunk.edges) {
          let before = edge.before.as_usize();
          rebuilt.extend_from_slice(&written[written_at..before]);
          written_at = before;
          rebuilt.push(NameRange {
            name: edge.name.to_arena_span(item.arena_base),
            range: edge.range.to_arena_span(item.arena_base),
          });
        }
        rebuilt.extend_from_slice(&written[written_at..]);
      } else {
        rebuilt.extend_from_slice(written);
      }
      rec.deps = RowRange::new(start, rebuilt.len());
    }
    rebuilt
  };
  seg.tabs.replace_deps(rebuilt);
}

impl Lockfile<'_> {
  /// Restore `workspaceEdges` with an injected, thread-safe edge source.
  ///
  /// A lockfile without that compact feature is returned unchanged. All
  /// conflicts and provider errors are checked before any spans are changed.
  ///
  /// # Examples
  ///
  /// ```
  /// use berry::ParseOptions;
  /// use std::collections::BTreeMap;
  ///
  /// let src = concat!(
  ///   "# This file is generated by running \"yarn install\" inside your project.\n",
  ///   "# Manual changes might be lost - proceed with caution!\n\n",
  ///   "__metadata:\n  version: 8\n  cacheKey: 10\n",
  ///   "  instanceGraph: 1\n  compactLockfile: workspaceEdges\n\n",
  ///   "\"app@workspace:packages/app\":\n",
  ///   "  resolution: \"app@workspace:packages/app\"\n",
  /// );
  /// let edges = [("local", "workspace:^")];
  /// let source = BTreeMap::from([("packages/app", edges.as_slice())]);
  /// let lockfile = ParseOptions::extended().parse(src)?
  ///   .with_workspace_edges_using(&source)?;
  /// assert_eq!(
  ///   lockfile.entry(berry::EntryId::new(0)).unwrap().dependencies().get("local").unwrap().range(),
  ///   "workspace:^",
  /// );
  /// # Ok::<(), Box<dyn std::error::Error>>(())
  /// ```
  ///
  /// # Errors
  ///
  /// Returns [`WorkspaceEdgesError`] for missing sources, malformed edges,
  /// conflicts with written dependencies, or an exceeded span offset limit.
  ///
  /// ```
  /// use berry::{ParseOptions, WorkspaceEdgesError};
  /// use std::collections::BTreeMap;
  ///
  /// let src = concat!(
  ///   "# This file is generated by running \"yarn install\" inside your project.\n",
  ///   "# Manual changes might be lost - proceed with caution!\n\n",
  ///   "__metadata:\n  version: 8\n  cacheKey: 10\n",
  ///   "  instanceGraph: 1\n  compactLockfile: workspaceEdges\n\n",
  ///   "\"app@workspace:packages/app\":\n",
  ///   "  resolution: \"app@workspace:packages/app\"\n",
  /// );
  /// let missing: BTreeMap<&str, &[(&str, &str)]> = BTreeMap::new();
  /// let error = ParseOptions::extended().parse(src)?
  ///   .with_workspace_edges_using(&missing).unwrap_err();
  /// assert!(matches!(error, WorkspaceEdgesError::Io { .. }));
  /// # Ok::<(), berry::Error>(())
  /// ```
  pub fn with_workspace_edges_using<S: WorkspaceEdgeSource + ?Sized>(
    mut self,
    source: &S,
  ) -> Result<Self, WorkspaceEdgesError> {
    if !self.compact().workspace_edges() {
      return Ok(self);
    }
    let text = self.text();
    let slabs = &self.slabs;
    let segments = &self.segs[..self.used];
    let items = workspaces(segments, slabs, text);
    if items.is_empty() {
      return Ok(self);
    }

    let threads = rayon::current_num_threads();
    let chunk_plans: Vec<ChunkPlan> = if items.len() <= 1 || threads <= 1 {
      vec![plan_chunk(&items, segments, slabs, text, source)?]
    } else {
      let chunk_size = items.len().div_ceil(threads.saturating_mul(4)).max(1);
      let results: Vec<Result<ChunkPlan, WorkspaceEdgesError>> = items
        .par_chunks(chunk_size)
        .map(|chunk| plan_chunk(chunk, segments, slabs, text, source))
        .collect();
      results.into_iter().collect::<Result<Vec<_>, _>>()?
    };

    let extra = chunk_plans
      .iter()
      .try_fold(0usize, |acc, chunk| acc.checked_add(chunk.bytes.len()))
      .ok_or(WorkspaceEdgesError::TooLarge)?;
    if extra == 0 {
      return Ok(self);
    }
    let base = self.source().len().saturating_add(1);
    if base.saturating_add(self.arena.len()).saturating_add(extra) > MAX_INPUT_LEN {
      return Err(WorkspaceEdgesError::TooLarge);
    }
    let seg_count = segments.len();
    let per_seg = items.len().div_ceil(seg_count.max(1));
    self.arena.reserve(extra);

    let mut by_segment: Vec<Vec<PlannedChunkEntry<'_>>> = (0..seg_count)
      .map(|_| Vec::with_capacity(per_seg))
      .collect();
    for chunk in &chunk_plans {
      let arena_base = ByteOffset::from_usize(base + self.arena.len());
      self.arena.push_str(&chunk.bytes);
      for &entry in &chunk.entries {
        by_segment[entry.segment.as_usize()].push(PlannedChunkEntry {
          arena_base,
          chunk,
          entry,
        });
      }
    }

    let parallel = chunk_plans.len() > 1;
    let windows = self.slabs.deps_windows();
    hydrate_segments(&mut self.segs[..self.used], windows, &by_segment, parallel);
    Ok(self)
  }

  /// Restore `workspaceEdges` from injected `package.json` text.
  ///
  /// # Errors
  ///
  /// Returns [`WorkspaceEdgesError`] if reading or parsing a manifest fails,
  /// if a restored edge conflicts with a written dependency, or if the arena
  /// span limit is exceeded.
  #[cfg(feature = "workspace-manifests")]
  pub fn with_workspace_manifests<M: WorkspaceManifestSource + ?Sized>(
    self,
    manifests: &M,
  ) -> Result<Self, WorkspaceEdgesError> {
    self.with_workspace_edges_using(&json::ManifestEdges(manifests))
  }

  /// Restore `workspaceEdges` from manifests under a project root.
  ///
  /// Workspace paths in untrusted lockfiles can contain `..`; callers must
  /// validate which paths may be read before using this adapter.
  ///
  /// # Errors
  ///
  /// Returns [`WorkspaceEdgesError`] if opening, reading, or parsing a
  /// workspace's `package.json` fails, if a conflict occurs, or if the arena
  /// span limit is exceeded.
  #[cfg(feature = "workspace-manifests")]
  pub fn with_workspace_edges(self, root: impl AsRef<Path>) -> Result<Self, WorkspaceEdgesError> {
    if !self.compact().workspace_edges() {
      return Ok(self);
    }
    let fs = FsWorkspaceManifests::new(root.as_ref());
    let adapter = fs::FsManifestEdges::new(&fs);
    self.with_workspace_edges_using(&adapter)
  }
}

const fn assert_send_sync<T: Send + Sync>() {}
const _: () = {
  assert_send_sync::<WorkspaceEdgesError>();
  #[cfg(feature = "workspace-manifests")]
  assert_send_sync::<FsWorkspaceManifests>();
};
