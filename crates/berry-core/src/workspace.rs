//! Restore compact workspace dependency edges from an injected source.
//!
//! Planning completes before any rows change, so provider errors or conflicts
//! leave the lockfile untouched. Workspaces are planned independently across
//! segments; the final span writes are deterministic.

use crate::graph::WorkspacePath;
use crate::ident::Locator;
use crate::lockfile::Lockfile;
use crate::pipeline::Segment;
use crate::scan::{MAX_INPUT_LEN, NameRange, Span, Text, len32};
use crate::table::Slabs;
use rayon::prelude::*;
use std::borrow::Borrow;
use std::collections::{BTreeMap, HashMap};
use std::fmt;
use std::hash::BuildHasher;
use std::io;
#[cfg(feature = "workspace-manifests")]
use std::path::Component;
use std::path::{Path, PathBuf};

#[cfg(feature = "workspace-manifests")]
use serde::de::{Deserializer, IgnoredAny, MapAccess, Visitor};
#[cfg(feature = "workspace-manifests")]
use serde_json::value::RawValue;
#[cfg(feature = "workspace-manifests")]
use std::borrow::Cow;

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
      let bytes = &self.edges.bytes;
      self.edges.rows.retain(|edge| edge.name(bytes) != name);
      return;
    }
    if self.edges.rows.capacity() == 0 {
      self.edges.rows.reserve(16);
      self.edges.bytes.reserve(256);
    }
    let start = self.edges.bytes.len();
    self.edges.bytes.push_str(name);
    let name = start..self.edges.bytes.len();
    let start = self.edges.bytes.len();
    self.edges.bytes.push_str(range);
    self.edges.rows.push(StagedEdge {
      name,
      range: start..self.edges.bytes.len(),
      before: 0,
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
  /// Return an error if the source cannot provide this workspace's edges.
  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError>;
}

fn missing(workspace: WorkspacePath<'_>) -> WorkspaceEdgesError {
  WorkspaceEdgesError::Io {
    path: workspace.as_path().join("package.json"),
    source: io::Error::new(io::ErrorKind::NotFound, "workspace edges not found"),
  }
}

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

// Preserve the original Vec-returning closure adapter for existing callers.
// Implement WorkspaceEdgeSource directly to stream from a borrowed callback.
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

/// Supplies the raw `package.json` text of a workspace.
///
/// Implementations must be safe to call concurrently. Parsing and precedence
/// of dependency fields are handled by the library.
#[cfg(feature = "workspace-manifests")]
pub trait WorkspaceManifestSource: Sync {
  /// Path to report in I/O, JSON, or conflict errors.
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    workspace.as_path().join("package.json")
  }

  /// Read one manifest; borrowed text need only live for this call.
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>>;
}

/// Read workspace manifests relative to a project root.
///
/// The workspace path is a relative label, not a filesystem sandbox.
/// Validate untrusted lockfiles before using this filesystem adapter.
#[cfg(feature = "workspace-manifests")]
#[derive(Debug, Clone)]
pub struct FsWorkspaceManifests {
  root: PathBuf,
}

#[cfg(feature = "workspace-manifests")]
impl FsWorkspaceManifests {
  /// Set the project root used to resolve workspace paths.
  pub fn new(root: impl Into<PathBuf>) -> Self {
    Self { root: root.into() }
  }

  /// The configured project root.
  #[must_use]
  pub fn root(&self) -> &Path {
    &self.root
  }
}

#[cfg(feature = "workspace-manifests")]
impl WorkspaceManifestSource for FsWorkspaceManifests {
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    self.root.join(workspace.as_path()).join("package.json")
  }

  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    let mut depth = 0usize;
    for component in workspace.as_path().components() {
      match component {
        Component::Normal(_) => depth += 1,
        Component::ParentDir if depth > 0 => depth -= 1,
        Component::CurDir => {}
        Component::ParentDir | Component::RootDir | Component::Prefix(_) => {
          return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "workspace path escapes the project root",
          ));
        }
      }
    }
    std::fs::read_to_string(self.manifest_path(workspace)).map(Cow::Owned)
  }
}

#[cfg(feature = "workspace-manifests")]
impl WorkspaceManifestSource for BTreeMap<String, String> {
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self
      .get(workspace.as_str())
      .map(|value| Cow::Borrowed(value.as_str()))
      .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "workspace manifest not found"))
  }
}

#[cfg(feature = "workspace-manifests")]
impl<S: BuildHasher + Sync> WorkspaceManifestSource for HashMap<String, String, S> {
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self
      .get(workspace.as_str())
      .map(|value| Cow::Borrowed(value.as_str()))
      .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "workspace manifest not found"))
  }
}

#[cfg(feature = "workspace-manifests")]
impl WorkspaceManifestSource for BTreeMap<&str, &str> {
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self
      .get(workspace.as_str())
      .map(|value| Cow::Borrowed(*value))
      .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "workspace manifest not found"))
  }
}

#[cfg(feature = "workspace-manifests")]
impl<F> WorkspaceManifestSource for F
where
  F: for<'a> Fn(WorkspacePath<'a>) -> io::Result<String> + Sync,
{
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self(workspace).map(Cow::Owned)
  }
}

#[cfg(feature = "workspace-manifests")]
struct ManifestEdges<'m, M: ?Sized>(&'m M);

#[cfg(feature = "workspace-manifests")]
impl<M: WorkspaceManifestSource + ?Sized> WorkspaceEdgeSource for ManifestEdges<'_, M> {
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    self.0.manifest_path(workspace)
  }

  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError> {
    let manifest = self
      .0
      .read_manifest(workspace)
      .map_err(|source| WorkspaceEdgesError::Io {
        path: self.manifest_path(workspace),
        source,
      })?;
    extract_workspace_edges(&manifest, || self.manifest_path(workspace), sink)
  }
}

#[cfg(feature = "workspace-manifests")]
fn extract_workspace_edges(
  manifest: &str,
  path: impl Fn() -> PathBuf,
  sink: &mut WorkspaceEdgeSink<'_>,
) -> Result<(), WorkspaceEdgesError> {
  let malformed = |detail| WorkspaceEdgesError::Manifest {
    path: path(),
    detail,
  };
  let fields: ManifestFields<'_> =
    serde_json::from_str(manifest).map_err(|error| malformed(error.to_string()))?;
  for (field, raw) in [
    ("dependencies", fields.dependencies),
    ("optionalDependencies", fields.optional_dependencies),
    ("devDependencies", fields.dev_dependencies),
  ] {
    let Some(raw) = raw else {
      continue;
    };
    if !raw.get().trim_start().starts_with('{') {
      return Err(malformed(format!("{field} must be an object")));
    }
    let mut rows: DependencyRows<'_> =
      serde_json::from_str(raw.get()).map_err(|error| malformed(error.to_string()))?;
    // JSON objects keep only the final value of a duplicate key. Check types
    // only after deduplication, so overwritten malformed values do not fail.
    rows
      .0
      .sort_unstable_by(|left, right| left.0.0.cmp(&right.0.0).then_with(|| right.2.cmp(&left.2)));
    rows.0.dedup_by(|left, right| left.0.0 == right.0.0);
    for (name, raw, _) in rows.0 {
      let range: JsonStr<'_> = serde_json::from_str(raw.get())
        .map_err(|_| malformed(format!("{field}.{} must be a string", name.0)))?;
      sink.push(&name.0, &range.0);
    }
  }
  Ok(())
}

#[cfg(feature = "workspace-manifests")]
struct JsonStr<'de>(Cow<'de, str>);

#[cfg(feature = "workspace-manifests")]
impl<'de> serde::Deserialize<'de> for JsonStr<'de> {
  fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct StrVisitor;

    impl<'de> Visitor<'de> for StrVisitor {
      type Value = JsonStr<'de>;

      fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a string")
      }

      fn visit_borrowed_str<E: serde::de::Error>(self, value: &'de str) -> Result<Self::Value, E> {
        Ok(JsonStr(Cow::Borrowed(value)))
      }

      fn visit_str<E: serde::de::Error>(self, value: &str) -> Result<Self::Value, E> {
        Ok(JsonStr(Cow::Owned(value.to_owned())))
      }

      fn visit_string<E: serde::de::Error>(self, value: String) -> Result<Self::Value, E> {
        Ok(JsonStr(Cow::Owned(value)))
      }
    }

    deserializer.deserialize_str(StrVisitor)
  }
}

#[cfg(feature = "workspace-manifests")]
struct DependencyRows<'de>(Vec<(JsonStr<'de>, &'de RawValue, usize)>);

#[cfg(feature = "workspace-manifests")]
impl<'de> serde::Deserialize<'de> for DependencyRows<'de> {
  fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct RowsVisitor;

    impl<'de> Visitor<'de> for RowsVisitor {
      type Value = DependencyRows<'de>;

      fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a dependency object")
      }

      fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
        let mut rows = Vec::with_capacity(map.size_hint().unwrap_or(16));
        while let Some(name) = map.next_key::<JsonStr<'de>>()? {
          rows.push((name, map.next_value::<&'de RawValue>()?, rows.len()));
        }
        Ok(DependencyRows(rows))
      }
    }

    deserializer.deserialize_map(RowsVisitor)
  }
}

#[cfg(feature = "workspace-manifests")]
#[derive(Default)]
struct ManifestFields<'de> {
  dependencies: Option<&'de RawValue>,
  optional_dependencies: Option<&'de RawValue>,
  dev_dependencies: Option<&'de RawValue>,
}

#[cfg(feature = "workspace-manifests")]
impl<'de> serde::Deserialize<'de> for ManifestFields<'de> {
  fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct FieldsVisitor;

    impl<'de> Visitor<'de> for FieldsVisitor {
      type Value = ManifestFields<'de>;

      fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a package.json object")
      }

      fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
        let mut fields = ManifestFields::default();
        while let Some(name) = map.next_key::<JsonStr<'de>>()? {
          match name.0.as_ref() {
            "dependencies" => fields.dependencies = Some(map.next_value()?),
            "optionalDependencies" => fields.optional_dependencies = Some(map.next_value()?),
            "devDependencies" => fields.dev_dependencies = Some(map.next_value()?),
            _ => {
              map.next_value::<IgnoredAny>()?;
            }
          }
        }
        Ok(fields)
      }
    }

    deserializer.deserialize_map(FieldsVisitor)
  }
}

#[derive(Debug)]
struct StagedEdge {
  name: std::ops::Range<usize>,
  range: std::ops::Range<usize>,
  before: usize,
}

impl StagedEdge {
  fn name<'a>(&self, bytes: &'a str) -> &'a str {
    &bytes[self.name.clone()]
  }

  fn range<'a>(&self, bytes: &'a str) -> &'a str {
    &bytes[self.range.clone()]
  }
}

#[derive(Debug, Default)]
struct StagedEdges {
  bytes: String,
  rows: Vec<StagedEdge>,
}

impl StagedEdges {
  fn finish(&mut self) {
    let bytes = &self.bytes;
    // Sort by name, then newest first: only the last occurrence survives.
    self.rows.sort_unstable_by(|left, right| {
      left
        .name(bytes)
        .cmp(right.name(bytes))
        .then_with(|| right.name.start.cmp(&left.name.start))
    });
    self
      .rows
      .dedup_by(|left, right| left.name(bytes) == right.name(bytes));
  }
}

struct PendingEntry {
  index: usize,
  edges: StagedEdges,
}

struct WorkspaceItem<'l> {
  segment: usize,
  index: usize,
  path: &'l str,
}

fn workspaces<'l>(segments: &[Segment], slabs: &Slabs, text: Text<'l>) -> Vec<WorkspaceItem<'l>> {
  let mut items = Vec::new();
  for (segment, seg) in segments.iter().enumerate() {
    for (index, rec) in slabs.entries(&seg.tabs).iter().enumerate() {
      let Some(path) = rec
        .resolution
        .opt(text)
        .and_then(Locator::from_resolution)
        .and_then(|locator| locator.reference().strip_prefix("workspace:"))
      else {
        continue;
      };
      items.push(WorkspaceItem {
        segment,
        index,
        path,
      });
    }
  }
  items
}

fn plan_workspace<S: WorkspaceEdgeSource + ?Sized>(
  item: &WorkspaceItem<'_>,
  segments: &[Segment],
  slabs: &Slabs,
  text: Text<'_>,
  source: &S,
) -> Result<Option<PendingEntry>, WorkspaceEdgesError> {
  let seg = &segments[item.segment];
  let deps = slabs.deps(&seg.tabs);
  let rec = &slabs.entries(&seg.tabs)[item.index];
  let workspace = WorkspacePath::new(item.path).map_err(|e| WorkspaceEdgesError::Manifest {
    path: PathBuf::from(item.path),
    detail: e.to_string(),
  })?;
  let mut edges = StagedEdges::default();
  source.collect_workspace_edges(workspace, &mut WorkspaceEdgeSink { edges: &mut edges })?;
  edges.finish();
  for edge in &edges.rows {
    let name = edge.name(&edges.bytes);
    let range = edge.range(&edges.bytes);
    if name.is_empty()
      || name.contains([':', '\n', '\r', '\0'])
      || name.trim() != name
      || range.contains(['\n', '\r', '\0'])
    {
      return Err(WorkspaceEdgesError::Manifest {
        path: source.manifest_path(workspace),
        detail: format!("invalid workspace dependency {name:?}"),
      });
    }
  }
  if edges.rows.is_empty() {
    return Ok(None);
  }
  let written = deps
    .get(rec.deps.0 as usize..rec.deps.1 as usize)
    .unwrap_or(&[]);
  let sorted = written
    .windows(2)
    .all(|pair| pair[0].name.get(text) < pair[1].name.get(text));
  let mut next = 0;
  for edge in &mut edges.rows {
    let name = edge.name(&edges.bytes);
    edge.before = if sorted {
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
      .get(edge.before)
      .is_some_and(|row| row.name.get(text) == name)
      || (!sorted && written.iter().any(|row| row.name.get(text) == name))
    {
      return Err(WorkspaceEdgesError::Conflict {
        path: source.manifest_path(workspace),
        name: name.to_owned(),
      });
    }
  }
  Ok(Some(PendingEntry {
    index: item.index,
    edges,
  }))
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
  ///   lockfile.entry(0).unwrap().dependencies().get("local").unwrap().range(),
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
    let pending: Vec<_> = if items.len() > 1 {
      items
        .par_iter()
        .map(|item| plan_workspace(item, segments, slabs, text, source))
        .collect()
    } else {
      items
        .iter()
        .map(|item| plan_workspace(item, segments, slabs, text, source))
        .collect()
    };
    let mut plans: Vec<Vec<PendingEntry>> = (0..segments.len()).map(|_| Vec::new()).collect();
    for (item, result) in items.iter().zip(pending) {
      if let Some(entry) = result? {
        plans[item.segment].push(entry);
      }
    }
    let extra = plans
      .iter()
      .flatten()
      .flat_map(|entry| {
        entry
          .edges
          .rows
          .iter()
          .map(|edge| (edge, &entry.edges.bytes))
      })
      .try_fold(0usize, |total, edge| {
        total
          .checked_add(edge.0.name(edge.1).len())?
          .checked_add(2)?
          .checked_add(edge.0.range(edge.1).len())
      })
      .ok_or(WorkspaceEdgesError::TooLarge)?;
    let base = self.source().len().saturating_add(1);
    if base.saturating_add(self.arena.len()).saturating_add(extra) > MAX_INPUT_LEN {
      return Err(WorkspaceEdgesError::TooLarge);
    }
    self.arena.reserve(extra);

    for (seg, planned) in self.segs[..self.used].iter_mut().zip(plans) {
      if planned.is_empty() {
        continue;
      }
      let (entries, deps) = self.slabs.workspace_rows(&mut seg.tabs);
      let previous = std::mem::take(deps);
      let added = planned
        .iter()
        .map(|entry| entry.edges.rows.len())
        .sum::<usize>();
      let mut rebuilt = Vec::with_capacity(previous.len() + added);
      let mut pending = planned.into_iter().peekable();
      for (index, rec) in entries.iter_mut().enumerate() {
        let written = previous
          .get(rec.deps.0 as usize..rec.deps.1 as usize)
          .unwrap_or(&[]);
        let start = len32(rebuilt.len());
        if pending.peek().is_some_and(|entry| entry.index == index) {
          if let Some(entry) = pending.next() {
            let mut written_at = 0;
            for edge in entry.edges.rows {
              rebuilt.extend_from_slice(&written[written_at..edge.before]);
              written_at = edge.before;
              let name_start = base + self.arena.len();
              self.arena.push_str(edge.name(&entry.edges.bytes));
              let name_end = base + self.arena.len();
              self.arena.push_str(": ");
              let range_start = base + self.arena.len();
              self.arena.push_str(edge.range(&entry.edges.bytes));
              rebuilt.push(NameRange {
                name: Span::new(name_start, name_end),
                range: Span::new(range_start, base + self.arena.len()),
              });
            }
            rebuilt.extend_from_slice(&written[written_at..]);
          }
        } else {
          rebuilt.extend_from_slice(written);
        }
        rec.deps = (start, len32(rebuilt.len()));
      }
      *deps = rebuilt;
    }
    Ok(self)
  }

  /// Restore `workspaceEdges` from injected `package.json` text.
  #[cfg(feature = "workspace-manifests")]
  pub fn with_workspace_manifests<M: WorkspaceManifestSource + ?Sized>(
    self,
    manifests: &M,
  ) -> Result<Self, WorkspaceEdgesError> {
    self.with_workspace_edges_using(&ManifestEdges(manifests))
  }

  /// Restore `workspaceEdges` from manifests under a project root.
  ///
  /// Workspace paths in untrusted lockfiles can contain `..`; callers must
  /// validate which paths may be read before using this adapter.
  #[cfg(feature = "workspace-manifests")]
  pub fn with_workspace_edges(self, root: impl AsRef<Path>) -> Result<Self, WorkspaceEdgesError> {
    self.with_workspace_manifests(&FsWorkspaceManifests::new(root.as_ref()))
  }
}

const fn assert_send_sync<T: Send + Sync>() {}
const _: () = {
  assert_send_sync::<WorkspaceEdgesError>();
  #[cfg(feature = "workspace-manifests")]
  assert_send_sync::<FsWorkspaceManifests>();
};

#[cfg(test)]
mod tests {
  use super::*;
  use crate::lockfile::{Buffers, Source};
  use crate::options::ParseOptions;
  use crate::pipeline::Plan;
  use std::error::Error as _;

  const HEADER: &str = "# This file is generated by running \"yarn install\" inside your project.\n# Manual changes might be lost - proceed with caution!\n\n__metadata:\n  version: 8\n  cacheKey: 10\n  instanceGraph: 1\n  compactLockfile: workspaceEdges\n\n";

  fn source(deps: &str) -> String {
    format!(
      "{HEADER}\"app@workspace:packages/app\":\n  resolution: \"app@workspace:packages/app\"\n  dependencies:\n{deps}  peerDependencies:\n    peer: \"workspace:*\"\n"
    )
  }

  fn names(lockfile: &Lockfile<'_>) -> Vec<(String, String)> {
    lockfile
      .entry(0)
      .unwrap()
      .dependencies()
      .iter()
      .map(|dep| (dep.ident().as_str().to_owned(), dep.range().to_owned()))
      .collect()
  }

  #[test]
  fn injected_edges_merge_in_name_order_without_copying_the_source() {
    let src = source("    alpha: \"npm:1\"\n    omega: \"npm:2\"\n");
    let provider = BTreeMap::from([(
      "packages/app".to_owned(),
      vec![
        ("zeta".to_owned(), "workspace:packages/zeta".to_owned()),
        ("beta".to_owned(), "workspace:^".to_owned()),
        ("ignored".to_owned(), "npm:1".to_owned()),
      ],
    )]);
    let lockfile = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&provider)
      .unwrap();
    assert_eq!(lockfile.source().as_ptr(), src.as_ptr());
    assert_eq!(lockfile.remaining(), "");
    assert_eq!(
      names(&lockfile),
      [
        ("alpha".into(), "npm:1".into()),
        ("beta".into(), "workspace:^".into()),
        ("omega".into(), "npm:2".into()),
        ("zeta".into(), "workspace:packages/zeta".into()),
      ]
    );
    assert_eq!(
      lockfile
        .entry(0)
        .unwrap()
        .dependencies()
        .get("beta")
        .unwrap()
        .range(),
      "workspace:^"
    );
    assert_eq!(
      lockfile
        .entry(0)
        .unwrap()
        .peer_dependencies()
        .get("peer")
        .unwrap()
        .range(),
      "workspace:*"
    );
    assert_eq!(lockfile.entry(0).unwrap().dependency_overrides().len(), 0);

    let hash: HashMap<_, _> = provider.into_iter().collect();
    let again = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&hash)
      .unwrap();
    assert_eq!(names(&again), names(&lockfile));
    let closure = |_: WorkspacePath<'_>| Ok(vec![("beta".into(), "workspace:^".into())]);
    let from_closure = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&closure)
      .unwrap();
    assert_eq!(
      from_closure
        .entry(0)
        .unwrap()
        .dependencies()
        .get("beta")
        .unwrap()
        .range(),
      "workspace:^"
    );
  }

  struct BorrowedSource<'a>(&'a [(&'a str, &'a str)]);

  impl WorkspaceEdgeSource for BorrowedSource<'_> {
    fn collect_workspace_edges(
      &self,
      _: WorkspacePath<'_>,
      sink: &mut WorkspaceEdgeSink<'_>,
    ) -> Result<(), WorkspaceEdgesError> {
      for &(name, range) in self.0 {
        sink.push(name, range);
      }
      Ok(())
    }
  }

  #[test]
  fn borrowed_maps_and_streaming_source_preserve_last_wins() {
    let src = source("");
    let rows = [
      ("removed", "workspace:^"),
      ("removed", "npm:1"),
      ("replaced", "bad\nrange"),
      ("replaced", "workspace:."),
      ("kept", "workspace:*"),
    ];
    let tree = BTreeMap::from([("packages/app", rows.as_slice())]);
    let expected = [
      ("kept".into(), "workspace:*".into()),
      ("replaced".into(), "workspace:.".into()),
    ];
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&tree)
      .unwrap();
    assert_eq!(names(&hydrated), expected);

    let hash: HashMap<_, _> = tree.into_iter().collect();
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&hash)
      .unwrap();
    assert_eq!(names(&hydrated), expected);

    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&BorrowedSource(&rows))
      .unwrap();
    assert_eq!(names(&hydrated), expected);
  }

  #[test]
  fn staging_discards_overwritten_invalid_edges_and_filters_removals() {
    let src = source("");
    let rows = [
      ("bad\nname", "workspace:^"),
      ("bad\nname", "npm:1"),
      ("kept", "workspace:^"),
      ("kept", "workspace:~"),
      ("removed", "workspace:*"),
      ("removed", "npm:1"),
      ("after", "workspace:."),
    ];
    let provider = BTreeMap::from([("packages/app", rows.as_slice())]);
    let lockfile = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&provider)
      .unwrap();
    assert_eq!(
      names(&lockfile),
      [
        ("after".into(), "workspace:.".into()),
        ("kept".into(), "workspace:~".into()),
      ]
    );
    assert_eq!(lockfile.entry(0).unwrap().dependencies().len(), 2);
  }

  #[test]
  fn conflicts_are_detected_even_when_written_edges_are_unsorted() {
    let src = source("    zeta: \"npm:1\"\n    alpha: \"npm:2\"\n    zeta: \"npm:3\"\n");
    let provider = BTreeMap::from([(
      "packages/app".to_owned(),
      vec![("alpha".to_owned(), "workspace:^".to_owned())],
    )]);
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&provider)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Conflict { ref name, .. } if name == "alpha"));
    assert_eq!(error.path(), Some(Path::new("packages/app/package.json")));
    assert!(error.to_string().contains("alpha"));

    let fresh = BTreeMap::from([(
      "packages/app".to_owned(),
      vec![
        ("beta".to_owned(), "workspace:^".to_owned()),
        ("beta".to_owned(), "workspace:.".to_owned()),
      ],
    )]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&fresh)
      .unwrap();
    assert_eq!(
      names(&hydrated)
        .iter()
        .map(|(name, _)| name.as_str())
        .collect::<Vec<_>>(),
      ["zeta", "alpha", "zeta", "beta"]
    );
    assert_eq!(
      hydrated
        .entry(0)
        .unwrap()
        .dependencies()
        .get("zeta")
        .unwrap()
        .range(),
      "npm:3"
    );
    assert_eq!(
      hydrated
        .entry(0)
        .unwrap()
        .dependencies()
        .get("beta")
        .unwrap()
        .range(),
      "workspace:."
    );
  }

  #[test]
  fn missing_sources_invalid_edges_and_standard_lockfiles() {
    let src = source("");
    let missing: BTreeMap<String, Vec<(String, String)>> = BTreeMap::new();
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&missing)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Io { .. }));
    assert_eq!(
      error.source().map(ToString::to_string).as_deref(),
      Some("workspace edges not found")
    );
    let invalid = |_: WorkspacePath<'_>| Ok(vec![("bad\nname".into(), "workspace:^".into())]);
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges_using(&invalid)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Manifest { .. }));
    assert_eq!(WorkspaceEdgesError::TooLarge.path(), None);

    let plain = src.replace("  compactLockfile: workspaceEdges\n", "");
    let never = |_: WorkspacePath<'_>| -> Result<Vec<(String, String)>, WorkspaceEdgesError> {
      panic!("source must not be read without workspaceEdges")
    };
    let lockfile = ParseOptions::extended()
      .parse(&plain)
      .unwrap()
      .with_workspace_edges_using(&never)
      .unwrap();
    assert_eq!(lockfile.entry(0).unwrap().dependencies().len(), 0);
  }

  #[test]
  fn segments_are_planned_in_parallel_and_committed_in_file_order() {
    use std::fmt::Write as _;
    let mut src = HEADER.to_owned();
    for i in 0..40 {
      writeln!(
        src,
        "\"app{i}@workspace:packages/app{i}\":\n  resolution: \"app{i}@workspace:packages/app{i}\"\n"
      ).unwrap();
    }
    let options = ParseOptions::extended();
    let pool = rayon::ThreadPoolBuilder::new()
      .num_threads(4)
      .build()
      .unwrap();
    let lockfile = pool.install(|| {
      let parsed = Lockfile::parse(
        Source::Borrowed(&src),
        &mut Buffers::new(),
        Plan::Target(200),
        options,
      )
      .unwrap();
      assert!(parsed.__segments() > 1);
      let provider = |workspace: WorkspacePath<'_>| {
        Ok(vec![(
          "local".into(),
          format!("workspace:{}", workspace.as_str()),
        )])
      };
      parsed.with_workspace_edges_using(&provider).unwrap()
    });
    assert_eq!(lockfile.len(), 40);
    for i in 0..40 {
      let expected = format!("workspace:packages/app{i}");
      assert_eq!(
        lockfile
          .entry(i)
          .unwrap()
          .dependencies()
          .get("local")
          .unwrap()
          .range(),
        expected
      );
    }
    assert_eq!(lockfile.source(), src);
  }

  #[test]
  fn one_segment_distributes_independent_workspaces() {
    use std::fmt::Write as _;
    use std::sync::atomic::{AtomicUsize, Ordering};
    struct Borrowed<'a, F>(&'a F);
    impl<F> WorkspaceEdgeSource for Borrowed<'_, F>
    where
      F: for<'a> Fn(WorkspacePath<'a>, &mut WorkspaceEdgeSink<'_>) -> Result<(), WorkspaceEdgesError>
        + Sync,
    {
      fn collect_workspace_edges(
        &self,
        path: WorkspacePath<'_>,
        sink: &mut WorkspaceEdgeSink<'_>,
      ) -> Result<(), WorkspaceEdgesError> {
        (self.0)(path, sink)
      }
    }

    let mut src = HEADER.to_owned();
    for i in 0..128 {
      writeln!(
        src,
        "\"app{i}@workspace:packages/app{i}\":\n  resolution: \"app{i}@workspace:packages/app{i}\"\n"
      )
      .unwrap();
    }
    let active = AtomicUsize::new(0);
    let peak = AtomicUsize::new(0);
    let source = |workspace: WorkspacePath<'_>,
                  sink: &mut WorkspaceEdgeSink<'_>|
     -> Result<(), WorkspaceEdgesError> {
      let now = active.fetch_add(1, Ordering::SeqCst) + 1;
      peak.fetch_max(now, Ordering::SeqCst);
      std::thread::sleep(std::time::Duration::from_millis(2));
      sink.push("local", workspace.as_str());
      sink.push("local", "workspace:^");
      active.fetch_sub(1, Ordering::SeqCst);
      Ok(())
    };
    let pool = rayon::ThreadPoolBuilder::new()
      .num_threads(4)
      .build()
      .unwrap();
    let lockfile = pool.install(|| {
      let parsed = Lockfile::parse(
        Source::Borrowed(&src),
        &mut Buffers::new(),
        Plan::Target(usize::MAX),
        ParseOptions::extended(),
      )
      .unwrap();
      assert_eq!(parsed.__segments(), 1);
      parsed
        .with_workspace_edges_using(&Borrowed(&source))
        .unwrap()
    });
    assert!(peak.load(Ordering::SeqCst) > 1);
    for entry in lockfile.entries() {
      assert_eq!(
        entry.dependencies().get("local").unwrap().range(),
        "workspace:^"
      );
    }
  }

  #[cfg(feature = "workspace-manifests")]
  #[test]
  fn manifest_field_precedence_and_all_in_memory_adapters() {
    let src = source("");
    let manifest = r#"{
      "dependencies": {"shared": "workspace:^", "kept": "workspace:*", "removed": "workspace:*"},
      "optionalDependencies": {"shared": "workspace:~", "removed": "npm:2"},
      "devDependencies": {"shared": "workspace:.", "dev": "workspace:packages/dev"},
      "peerDependencies": {"peerOnly": "workspace:*"}
    }"#;
    let expected = [
      ("dev".into(), "workspace:packages/dev".into()),
      ("kept".into(), "workspace:*".into()),
      ("shared".into(), "workspace:.".into()),
    ];
    let map = BTreeMap::from([("packages/app".to_owned(), manifest.to_owned())]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&map)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    assert!(
      hydrated
        .entry(0)
        .unwrap()
        .dependencies()
        .get("removed")
        .is_none()
    );
    assert!(
      hydrated
        .entry(0)
        .unwrap()
        .dependencies()
        .get("peerOnly")
        .is_none()
    );

    let hash: HashMap<_, _> = map.into_iter().collect();
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&hash)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    let borrowed = BTreeMap::from([("packages/app", manifest)]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&borrowed)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    let callback = |_: WorkspacePath<'_>| Ok(manifest.to_owned());
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&callback)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    let trait_object: &dyn WorkspaceManifestSource = &borrowed;
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(trait_object)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
  }

  #[cfg(feature = "workspace-manifests")]
  #[test]
  fn manifest_strings_borrow_when_possible_and_decode_escapes() {
    let src = source("");
    let manifest = r#"{
      "devDependencies": {"shared": "workspace:.", "new": "workspace:\u005e"},
      "dependencies": {"shared": "workspace:^", "renamed": "workspace:*"},
      "dependencies": {"shared": "workspace:~", "escaped\u004eame": "workspace:."},
      "optionalDependencies": {"shared": "npm:1", "renamed": "workspace:~"},
      "ignored": {"nested": ["any", {"value": true}]}
    }"#;
    let provider = BTreeMap::from([("packages/app", manifest)]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&provider)
      .unwrap();
    assert_eq!(
      names(&hydrated),
      [
        ("escapedName".into(), "workspace:.".into()),
        ("new".into(), "workspace:^".into()),
        ("renamed".into(), "workspace:~".into()),
        ("shared".into(), "workspace:.".into()),
      ]
    );
  }

  #[cfg(feature = "workspace-manifests")]
  #[test]
  fn overwritten_invalid_manifest_values_match_json_object_semantics() {
    let src = source("");
    let provider = BTreeMap::from([(
      "packages/app",
      r#"{"dependencies":null,"dependencies":{"kept":false,"kept":"workspace:^"}}"#,
    )]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&provider)
      .unwrap();
    assert_eq!(names(&hydrated), [("kept".into(), "workspace:^".into())]);

    let invalid = BTreeMap::from([(
      "packages/app",
      r#"{"dependencies":{"kept":"workspace:^","kept":false}}"#,
    )]);
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&invalid)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Manifest { .. }));
    assert!(
      error
        .to_string()
        .contains("dependencies.kept must be a string")
    );
  }

  #[cfg(feature = "workspace-manifests")]
  #[test]
  fn malformed_manifests_and_io_errors_report_the_manifest_path() {
    let src = source("");
    for json in [
      "null",
      "{",
      r#"{"dependencies":[]}"#,
      r#"{"optionalDependencies":{"bad":42}}"#,
      r#"{"devDependencies":null}"#,
    ] {
      let map = BTreeMap::from([("packages/app", json)]);
      let error = ParseOptions::extended()
        .parse(&src)
        .unwrap()
        .with_workspace_manifests(&map)
        .unwrap_err();
      assert!(
        matches!(error, WorkspaceEdgesError::Manifest { .. }),
        "{json}"
      );
      assert_eq!(error.path(), Some(Path::new("packages/app/package.json")));
    }
    let missing: BTreeMap<&str, &str> = BTreeMap::new();
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&missing)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Io { .. }));
    assert_eq!(error.path(), Some(Path::new("packages/app/package.json")));
  }

  #[cfg(feature = "workspace-manifests")]
  struct TempDir(PathBuf);

  #[cfg(feature = "workspace-manifests")]
  impl TempDir {
    fn new() -> Self {
      use std::sync::atomic::{AtomicU64, Ordering};
      static NEXT: AtomicU64 = AtomicU64::new(0);
      loop {
        let id = NEXT.fetch_add(1, Ordering::Relaxed);
        let dir = std::env::temp_dir().join(format!("berry-workspace-{}-{id}", std::process::id()));
        match std::fs::create_dir(&dir) {
          Ok(()) => return Self(dir),
          Err(e) if e.kind() == io::ErrorKind::AlreadyExists => {}
          Err(e) => panic!("could not create isolated test directory: {e}"),
        }
      }
    }
  }

  #[cfg(feature = "workspace-manifests")]
  impl Drop for TempDir {
    fn drop(&mut self) {
      std::fs::remove_dir_all(&self.0).expect("remove isolated test directory");
    }
  }

  #[cfg(feature = "workspace-manifests")]
  #[test]
  fn filesystem_adapter_reads_only_an_isolated_test_directory() {
    let temp = TempDir::new();
    let workspace = temp.0.join("packages/app");
    std::fs::create_dir_all(&workspace).unwrap();
    std::fs::write(
      workspace.join("package.json"),
      r#"{"dependencies":{"local":"workspace:packages/local"}}"#,
    )
    .unwrap();
    let adapter = FsWorkspaceManifests::new(temp.0.clone());
    assert_eq!(adapter.root(), temp.0);
    let src = source("");
    let lockfile = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&adapter)
      .unwrap();
    assert_eq!(
      names(&lockfile),
      [("local".into(), "workspace:packages/local".into())]
    );
    let lockfile = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges(&temp.0)
      .unwrap();
    assert_eq!(
      names(&lockfile),
      [("local".into(), "workspace:packages/local".into())]
    );

    std::fs::remove_file(workspace.join("package.json")).unwrap();
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&adapter)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Io { .. }));
    assert_eq!(error.path(), Some(workspace.join("package.json").as_path()));
    assert_eq!(
      adapter
        .read_manifest(WorkspacePath::new("../outside").unwrap())
        .unwrap_err()
        .kind(),
      io::ErrorKind::InvalidInput
    );
  }
}
