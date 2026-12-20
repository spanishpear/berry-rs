//! Opt-in lockfile extensions and bounded preamble inspection.

use crate::error::{Error, ErrorKind};
use crate::file::FileError;
use crate::lockfile::{Buffers, Lockfile, Metadata, Source};
use crate::pipeline::Plan;
use crate::report::{Report, StrictError, StrictFileError, inspect_lockfile};
use crate::{file, scan};
use std::fmt;
use std::num::NonZeroU8;
use std::ops::{BitAnd, BitAndAssign, BitOr, BitOrAssign};
use std::path::Path;
use std::str::FromStr;

/// Supported version of the embedded instance-graph schema.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct InstanceGraphVersion(NonZeroU8);

impl InstanceGraphVersion {
  /// The first instance-graph schema version.
  pub const V1: Self = Self(NonZeroU8::MIN);

  /// Return the numeric schema version.
  #[must_use]
  pub const fn get(self) -> u8 {
    self.0.get()
  }
}

impl fmt::Display for InstanceGraphVersion {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    self.0.fmt(f)
  }
}

/// A numeric instance-graph version that this parser does not support.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct UnsupportedGraphVersion;

impl fmt::Display for UnsupportedGraphVersion {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("unsupported instance-graph version")
  }
}

impl std::error::Error for UnsupportedGraphVersion {}

impl TryFrom<u8> for InstanceGraphVersion {
  type Error = UnsupportedGraphVersion;

  fn try_from(value: u8) -> Result<Self, Self::Error> {
    if value == Self::V1.get() {
      Ok(Self::V1)
    } else {
      Err(UnsupportedGraphVersion)
    }
  }
}

/// Features declared by `__metadata.compactLockfile`.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub struct CompactFeatures(u8);

impl CompactFeatures {
  /// No compact features.
  pub const NONE: Self = Self(0);
  /// Workspace dependencies may be restored from manifests.
  pub const WORKSPACE_EDGES: Self = Self(1);
  /// Workspace package resolutions may be derived from descriptors.
  pub const WORKSPACE_RESOLUTIONS: Self = Self(2);
  /// Registry package resolutions may be derived from versions.
  pub const NPM_RESOLUTIONS: Self = Self(4);
  /// Every currently supported compact feature.
  pub const ALL: Self = Self(7);

  /// Whether this set has no enabled features.
  #[must_use]
  pub const fn is_empty(self) -> bool {
    self.0 == 0
  }

  /// Whether workspace dependency hydration is enabled.
  #[must_use]
  pub const fn workspace_edges(self) -> bool {
    self.contains(Self::WORKSPACE_EDGES)
  }

  /// Whether workspace resolution derivation is enabled.
  #[must_use]
  pub const fn workspace_resolutions(self) -> bool {
    self.contains(Self::WORKSPACE_RESOLUTIONS)
  }

  /// Whether registry resolution derivation is enabled.
  #[must_use]
  pub const fn npm_resolutions(self) -> bool {
    self.contains(Self::NPM_RESOLUTIONS)
  }

  /// Whether every flag in `other` is enabled.
  #[must_use]
  pub const fn contains(self, other: Self) -> bool {
    self.0 & other.0 == other.0
  }

  /// Combine two sets of compact features.
  #[must_use]
  pub const fn union(self, other: Self) -> Self {
    Self(self.0 | other.0)
  }

  /// Keep only features enabled in both sets.
  #[must_use]
  pub const fn intersection(self, other: Self) -> Self {
    Self(self.0 & other.0)
  }

  /// Parse a non-empty, uniquely named, `", "`-delimited feature list.
  pub(crate) fn parse_header(value: &str) -> Option<Self> {
    if value.is_empty() || value.split(',').count() != value.split(", ").count() {
      return None;
    }
    let mut features = Self::NONE;
    for name in value.split(", ") {
      let flag = match name {
        "workspaceEdges" => Self::WORKSPACE_EDGES,
        "workspaceResolutions" => Self::WORKSPACE_RESOLUTIONS,
        "npmResolutions" => Self::NPM_RESOLUTIONS,
        _ => return None,
      };
      if features.contains(flag) {
        return None;
      }
      features |= flag;
    }
    Some(features)
  }
}

impl BitOr for CompactFeatures {
  type Output = Self;
  fn bitor(self, rhs: Self) -> Self {
    self.union(rhs)
  }
}

impl BitOrAssign for CompactFeatures {
  fn bitor_assign(&mut self, rhs: Self) {
    *self = self.union(rhs);
  }
}

impl BitAnd for CompactFeatures {
  type Output = Self;
  fn bitand(self, rhs: Self) -> Self {
    self.intersection(rhs)
  }
}

impl BitAndAssign for CompactFeatures {
  fn bitand_assign(&mut self, rhs: Self) {
    *self = self.intersection(rhs);
  }
}

impl fmt::Display for CompactFeatures {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let mut separator = "";
    for (flag, name) in [
      (Self::WORKSPACE_EDGES, "workspaceEdges"),
      (Self::WORKSPACE_RESOLUTIONS, "workspaceResolutions"),
      (Self::NPM_RESOLUTIONS, "npmResolutions"),
    ] {
      if self.contains(flag) {
        f.write_str(separator)?;
        f.write_str(name)?;
        separator = ", ";
      }
    }
    Ok(())
  }
}

/// A compact feature list with an unknown, duplicate, or malformed name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CompactParseError;

impl fmt::Display for CompactParseError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("invalid compact feature list")
  }
}

impl std::error::Error for CompactParseError {}

impl TryFrom<&str> for CompactFeatures {
  type Error = CompactParseError;

  fn try_from(value: &str) -> Result<Self, Self::Error> {
    Self::parse_header(value).ok_or(CompactParseError)
  }
}

impl FromStr for CompactFeatures {
  type Err = CompactParseError;

  fn from_str(value: &str) -> Result<Self, Self::Err> {
    Self::try_from(value)
  }
}

/// Controls acceptance of embedded instance-graph, compact metadata, and
/// opt-in physical source-span capture.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
#[allow(clippy::struct_excessive_bools)]
pub struct ParseOptions {
  instance_graph: bool,
  compact: CompactFeatures,
  strict_metadata: bool,
  source_spans: bool,
}

impl ParseOptions {
  /// Standard Yarn lockfile behavior, identical to [`Self::standard`].
  #[must_use]
  pub const fn new() -> Self {
    Self::standard()
  }

  /// The original parser behavior with no extended metadata scanning and no
  /// physical source-span capture (`NoCapture` zero-cost default path).
  #[must_use]
  pub const fn standard() -> Self {
    Self {
      instance_graph: false,
      compact: CompactFeatures::NONE,
      strict_metadata: false,
      source_spans: false,
    }
  }

  /// Enable every supported extension and reject unknown metadata keys.
  ///
  /// Physical source-span capture remains opt-in via [`Self::source_spans`] so
  /// extended consumers that do not hash raw stanzas pay zero span-slab cost.
  ///
  /// # Examples
  ///
  /// ```
  /// use berry::ParseOptions;
  ///
  /// let options = ParseOptions::extended();
  /// assert!(options.allows_instance_graph());
  /// assert!(options.allowed_compact().workspace_edges());
  /// assert!(options.is_strict_metadata());
  /// assert!(!options.captures_source_spans());
  /// ```
  #[must_use]
  pub const fn extended() -> Self {
    Self {
      instance_graph: true,
      compact: CompactFeatures::ALL,
      strict_metadata: true,
      source_spans: false,
    }
  }

  /// Allow or reject instance-graph metadata and entry properties.
  #[must_use]
  pub const fn instance_graph(mut self, enabled: bool) -> Self {
    self.instance_graph = enabled;
    self
  }

  /// Set the compact features that the parser accepts.
  #[must_use]
  pub const fn compact(mut self, features: CompactFeatures) -> Self {
    self.compact = features;
    self
  }

  /// Reject unknown metadata keys when `strict` is true.
  #[must_use]
  pub const fn strict_metadata(mut self, strict: bool) -> Self {
    self.strict_metadata = strict;
    self
  }

  /// Capture exact physical source byte spans per entry in a parallel disjoint
  /// slab (`Capture` mode), enabling [`EntryView::source_span`](crate::EntryView::source_span)
  /// and [`EntryView::raw_bytes`](crate::EntryView::raw_bytes).
  ///
  /// Disabled by default (`NoCapture`) so consumers that do not need raw stanza
  /// bytes pay zero extra slabs or scan instructions.
  #[must_use]
  pub const fn source_spans(mut self, enabled: bool) -> Self {
    self.source_spans = enabled;
    self
  }

  /// Whether instance graphs are permitted.
  #[must_use]
  pub const fn allows_instance_graph(&self) -> bool {
    self.instance_graph
  }

  /// Compact features permitted in the metadata header.
  #[must_use]
  pub const fn allowed_compact(&self) -> CompactFeatures {
    self.compact
  }

  /// Whether unknown metadata keys are errors.
  #[must_use]
  pub const fn is_strict_metadata(&self) -> bool {
    self.strict_metadata
  }

  /// Whether physical per-entry source spans are captured during parsing.
  #[must_use]
  pub const fn captures_source_spans(&self) -> bool {
    self.source_spans
  }

  /// Parse borrowed UTF-8 lockfile text under these options.
  ///
  /// # Errors
  ///
  /// Returns an [`Error`] if the header, `__metadata`, entry grammar, or
  /// compact resolution derivation fails, or if the input exceeds 4 GiB.
  pub fn parse<'a>(&self, src: &'a str) -> Result<Lockfile<'a>, Error> {
    self.parse_with(src, &mut Buffers::new())
  }

  /// Parse borrowed UTF-8 text with reusable storage.
  ///
  /// # Errors
  ///
  /// Returns an [`Error`] under the same conditions as [`Self::parse`], keeping
  /// reusable storage inside `buffers`.
  pub fn parse_with<'a>(&self, src: &'a str, buffers: &mut Buffers) -> Result<Lockfile<'a>, Error> {
    Lockfile::parse(Source::Borrowed(src), buffers, Plan::Auto, *self)
  }

  /// Validate bytes as UTF-8 and parse them under these options.
  ///
  /// # Errors
  ///
  /// Returns [`ErrorKind::InvalidUtf8`] at the end of the longest valid UTF-8
  /// prefix if `src` is not valid UTF-8, or any parse [`Error`] from [`Self::parse`].
  pub fn parse_bytes<'a>(&self, src: &'a [u8]) -> Result<Lockfile<'a>, Error> {
    self.parse_bytes_with(src, &mut Buffers::new())
  }

  /// Validate bytes as UTF-8 and parse them with reusable storage.
  ///
  /// # Errors
  ///
  /// Returns an [`Error`] under the same conditions as [`Self::parse_bytes`],
  /// keeping reusable storage inside `buffers`.
  pub fn parse_bytes_with<'a>(
    &self,
    src: &'a [u8],
    buffers: &mut Buffers,
  ) -> Result<Lockfile<'a>, Error> {
    Lockfile::parse_raw(src, buffers, *self, |bytes| {
      // SAFETY: `Lockfile::parse_raw` only invokes this constructor after
      // validating every byte of `bytes` as UTF-8, and `&[u8]` implements `StableBytes`.
      Source::Borrowed(unsafe { std::str::from_utf8_unchecked(bytes) })
    })
    .map_err(|(e, _)| e)
  }

  /// Read or map a file and parse it under these options.
  ///
  /// # Errors
  ///
  /// Returns [`FileError::Io`] on filesystem failure or [`FileError::Parse`]
  /// on UTF-8 or lockfile validation errors.
  pub fn parse_file(&self, path: impl AsRef<Path>) -> Result<Lockfile<'static>, FileError> {
    self.parse_file_with(path, &mut Buffers::new())
  }

  /// Read or map a file and parse it with reusable storage.
  ///
  /// # Errors
  ///
  /// Returns a [`FileError`] under the same conditions as [`Self::parse_file`],
  /// keeping reusable storage inside `buffers`.
  pub fn parse_file_with(
    &self,
    path: impl AsRef<Path>,
    buffers: &mut Buffers,
  ) -> Result<Lockfile<'static>, FileError> {
    file::parse_file_with(path.as_ref(), buffers, *self)
  }

  /// Parse borrowed UTF-8 lockfile text and produce a completeness [`Report`].
  ///
  /// Call [`Report::require_complete`] to enforce strict completeness with zero
  /// unparsed tail or duplicate `__metadata:` blocks.
  ///
  /// # Errors
  ///
  /// Returns a fatal parse [`Error`] under the same conditions as [`Self::parse`].
  pub fn inspect<'a>(&self, src: &'a str) -> Result<Report<'a>, Error> {
    self.inspect_with(src, &mut Buffers::new())
  }

  /// [`Self::inspect`] reusing storage in `buffers`.
  pub fn inspect_with<'a>(&self, src: &'a str, buffers: &mut Buffers) -> Result<Report<'a>, Error> {
    self.parse_with(src, buffers).map(inspect_lockfile)
  }

  /// Validate UTF-8 bytes, parse, and produce a completeness [`Report`].
  pub fn inspect_bytes<'a>(&self, src: &'a [u8]) -> Result<Report<'a>, Error> {
    self.inspect_bytes_with(src, &mut Buffers::new())
  }

  /// [`Self::inspect_bytes`] reusing storage in `buffers`.
  pub fn inspect_bytes_with<'a>(
    &self,
    src: &'a [u8],
    buffers: &mut Buffers,
  ) -> Result<Report<'a>, Error> {
    self.parse_bytes_with(src, buffers).map(inspect_lockfile)
  }

  /// Map or read a file, parse, and produce a completeness [`Report`].
  pub fn inspect_file(&self, path: impl AsRef<Path>) -> Result<Report<'static>, FileError> {
    self.inspect_file_with(path, &mut Buffers::new())
  }

  /// [`Self::inspect_file`] reusing storage in `buffers`.
  pub fn inspect_file_with(
    &self,
    path: impl AsRef<Path>,
    buffers: &mut Buffers,
  ) -> Result<Report<'static>, FileError> {
    self.parse_file_with(path, buffers).map(inspect_lockfile)
  }

  /// Parse borrowed UTF-8 lockfile text and require strict completeness (zero
  /// unparsed trailing text and zero duplicate `__metadata:` blocks).
  ///
  /// # Errors
  ///
  /// Returns [`StrictError::Parse`] on fatal syntax/header errors, or
  /// [`StrictError::Incomplete`] carrying the diagnostic [`Report`] if any
  /// trailing text or duplicate `__metadata:` block was encountered.
  pub fn parse_strict<'a>(&self, src: &'a str) -> Result<Lockfile<'a>, StrictError<'a>> {
    self.parse_strict_with(src, &mut Buffers::new())
  }

  /// [`Self::parse_strict`] reusing storage in `buffers`.
  ///
  /// # Errors
  ///
  /// Returns [`StrictError`] under the same conditions as [`Self::parse_strict`].
  pub fn parse_strict_with<'a>(
    &self,
    src: &'a str,
    buffers: &mut Buffers,
  ) -> Result<Lockfile<'a>, StrictError<'a>> {
    self
      .inspect_with(src, buffers)?
      .require_complete()
      .map_err(StrictError::Incomplete)
  }

  /// Validate UTF-8 bytes, parse, and require strict completeness.
  ///
  /// # Errors
  ///
  /// Returns [`StrictError::Parse`] on UTF-8 or fatal parse errors, or
  /// [`StrictError::Incomplete`] if trailing text or duplicate metadata blocks
  /// were encountered.
  pub fn parse_bytes_strict<'a>(&self, src: &'a [u8]) -> Result<Lockfile<'a>, StrictError<'a>> {
    self.parse_bytes_strict_with(src, &mut Buffers::new())
  }

  /// [`Self::parse_bytes_strict`] reusing storage in `buffers`.
  ///
  /// # Errors
  ///
  /// Returns [`StrictError`] under the same conditions as [`Self::parse_bytes_strict`].
  pub fn parse_bytes_strict_with<'a>(
    &self,
    src: &'a [u8],
    buffers: &mut Buffers,
  ) -> Result<Lockfile<'a>, StrictError<'a>> {
    self
      .inspect_bytes_with(src, buffers)?
      .require_complete()
      .map_err(StrictError::Incomplete)
  }

  /// Map or read a file, parse, and require strict completeness.
  ///
  /// # Errors
  ///
  /// Returns [`StrictFileError::File`] on filesystem, UTF-8, or fatal parse
  /// errors, or [`StrictFileError::Incomplete`] if trailing text or duplicate
  /// metadata blocks were encountered.
  pub fn parse_file_strict(
    &self,
    path: impl AsRef<Path>,
  ) -> Result<Lockfile<'static>, StrictFileError> {
    self.parse_file_strict_with(path, &mut Buffers::new())
  }

  /// [`Self::parse_file_strict`] reusing storage in `buffers`.
  ///
  /// # Errors
  ///
  /// Returns [`StrictFileError`] under the same conditions as [`Self::parse_file_strict`].
  pub fn parse_file_strict_with(
    &self,
    path: impl AsRef<Path>,
    buffers: &mut Buffers,
  ) -> Result<Lockfile<'static>, StrictFileError> {
    self
      .inspect_file_with(path, buffers)?
      .require_complete()
      .map_err(StrictFileError::Incomplete)
  }

  /// Inspect a complete metadata prefix without parsing any entries.
  ///
  /// The supplied prefix must end after the metadata separator or continue
  /// with an unindented entry; it must contain literal `version` and
  /// `cacheKey` lines.
  ///
  /// # Errors
  ///
  /// Returns [`ErrorKind::InvalidHeader`] for an invalid header,
  /// [`ErrorKind::InvalidMetadata`] for missing, malformed, or truncated
  /// metadata, and extension-specific errors for unsupported values.
  ///
  /// # Examples
  ///
  /// ```
  /// use berry::{CompactFeatures, InstanceGraphVersion, ParseOptions};
  ///
  /// let prefix = concat!(
  ///   "# This file is generated by running \"yarn install\" inside your project.\n",
  ///   "# Manual changes might be lost - proceed with caution!\n\n",
  ///   "__metadata:\n",
  ///   "  version: 8\n",
  ///   "  cacheKey: 10\n",
  ///   "  instanceGraph: 1\n",
  ///   "  compactLockfile: workspaceEdges\n\n",
  /// );
  /// let options = ParseOptions::extended();
  /// let metadata = options.parse_preamble(prefix).unwrap();
  /// assert_eq!(metadata.metadata().version, "8");
  /// assert_eq!(metadata.instance_graph(), Some(InstanceGraphVersion::V1));
  /// assert_eq!(metadata.compact(), CompactFeatures::WORKSPACE_EDGES);
  /// assert_eq!(metadata.body_offset(), prefix.len());
  /// ```
  pub fn parse_preamble<'a>(&self, prefix: &'a str) -> Result<PreambleMetadata<'a>, Error> {
    let pre = scan::preamble(prefix.as_bytes(), *self)?;
    let body = pre.body.as_usize();
    if !prefix[..body].ends_with("\n\n") || prefix[body..].starts_with([' ', '\t']) {
      return Err(Error::new(ErrorKind::InvalidMetadata, body));
    }
    Ok(PreambleMetadata {
      metadata: Metadata {
        version: pre.version.get_src(prefix),
        cache_key: pre.cache_key.get_src(prefix),
      },
      instance_graph: pre.instance_graph,
      compact: pre.compact,
      body_offset: body,
    })
  }
}

/// Borrowed metadata extracted from a lockfile prefix.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PreambleMetadata<'a> {
  metadata: Metadata<'a>,
  instance_graph: Option<InstanceGraphVersion>,
  compact: CompactFeatures,
  body_offset: usize,
}

impl<'a> PreambleMetadata<'a> {
  /// Return the ordinary lockfile metadata.
  #[must_use]
  pub const fn metadata(&self) -> Metadata<'a> {
    self.metadata
  }

  /// Return the embedded graph version, if declared.
  #[must_use]
  pub const fn instance_graph(&self) -> Option<InstanceGraphVersion> {
    self.instance_graph
  }

  /// Return the compact features declared by the header.
  #[must_use]
  pub const fn compact(&self) -> CompactFeatures {
    self.compact
  }

  /// Return the byte offset immediately after the metadata block.
  #[must_use]
  pub const fn body_offset(&self) -> usize {
    self.body_offset
  }
}

const fn assert_send_sync<T: Send + Sync>() {}
const _: () = {
  assert_send_sync::<InstanceGraphVersion>();
  assert_send_sync::<CompactFeatures>();
  assert_send_sync::<PreambleMetadata<'static>>();
  assert_send_sync::<ParseOptions>();
  assert_send_sync::<CompactParseError>();
  assert_send_sync::<UnsupportedGraphVersion>();
};

#[cfg(test)]
mod tests {
  use super::*;
  use crate::OverrideTargetKind;

  const HEADER: &str = "# This file is generated by running \"yarn install\" inside your project.\n# Manual changes might be lost - proceed with caution!\n\n";

  fn source(lines: &str, body: &str) -> String {
    format!("{HEADER}__metadata:\n  version: 8\n  cacheKey: 10\n{lines}\n{body}")
  }

  #[test]
  fn compact_names_are_unique_and_display_is_canonical() {
    let value = "workspaceEdges, workspaceResolutions, npmResolutions";
    assert_eq!(
      CompactFeatures::try_from(value).ok(),
      Some(CompactFeatures::ALL)
    );
    for malformed in [
      "",
      "npmResolutions, npmResolutions",
      "npmResolutions,workspaceEdges",
      "npmResolutions, ",
      "other",
    ] {
      assert!(
        CompactFeatures::try_from(malformed).is_err(),
        "{malformed:?}"
      );
    }
    assert_eq!(
      CompactFeatures::try_from("workspaceResolutions, workspaceEdges").ok(),
      Some(CompactFeatures::WORKSPACE_RESOLUTIONS | CompactFeatures::WORKSPACE_EDGES)
    );
    assert_eq!(CompactFeatures::ALL.to_string(), value);
    assert_eq!(value.parse::<CompactFeatures>(), Ok(CompactFeatures::ALL));
    assert_eq!("other".parse::<CompactFeatures>(), Err(CompactParseError));
    assert_eq!(
      (CompactFeatures::ALL & CompactFeatures::NPM_RESOLUTIONS).to_string(),
      "npmResolutions"
    );
    assert_eq!(
      InstanceGraphVersion::try_from(1).ok(),
      Some(InstanceGraphVersion::V1)
    );
    assert!(InstanceGraphVersion::try_from(2).is_err());
  }

  #[test]
  fn options_preserve_standard_behavior_and_validate_metadata_when_opted_in() {
    let standard = ParseOptions::standard();
    assert_eq!(standard, ParseOptions::new());
    assert_eq!(standard, ParseOptions::default());
    assert!(!standard.allows_instance_graph());
    assert!(standard.allowed_compact().is_empty());
    assert!(!standard.is_strict_metadata());
    let src = source(
      "  unknown: value\n  instanceGraph: 2\n",
      "a@npm:1:\n  version: 1\n",
    );
    let lf = standard.parse(&src).unwrap();
    assert_eq!(lf.len(), 0);
    assert!(lf.remaining().starts_with("unknown: value"));
    assert!(!lf.has_instance_graph());
    let strict = standard.strict_metadata(true);
    assert!(strict.is_strict_metadata());
    assert_eq!(
      strict.parse(&src).unwrap_err().kind(),
      ErrorKind::UnknownMetadata
    );

    let extended = ParseOptions::extended();
    assert!(extended.allows_instance_graph());
    assert!(extended.allowed_compact().contains(CompactFeatures::ALL));
    assert_eq!(
      extended
        .parse(&source("  instanceGraph: 2\n", ""))
        .unwrap_err()
        .kind(),
      ErrorKind::UnsupportedInstanceGraph
    );
    assert_eq!(
      extended
        .parse(&source("  compactLockfile: npmResolutions\n", ""))
        .unwrap_err()
        .kind(),
      ErrorKind::CompactWithoutInstanceGraph
    );
    for flags in [
      "other",
      "npmResolutions,npmResolutions",
      "npmResolutions, npmResolutions",
    ] {
      let src = source(
        &format!("  instanceGraph: 1\n  compactLockfile: {flags}\n"),
        "",
      );
      assert_eq!(
        extended.parse(&src).unwrap_err().kind(),
        ErrorKind::UnknownCompactOption
      );
    }
    let src = source("  instanceGraph: 1\n  instanceGraph: 1\n", "");
    assert_eq!(
      extended.parse(&src).unwrap_err().kind(),
      ErrorKind::InvalidMetadata
    );
    let src = source(
      "  instanceGraph: 1\n  compactLockfile: npmResolutions\n",
      "",
    );
    assert_eq!(
      extended
        .compact(CompactFeatures::WORKSPACE_EDGES)
        .parse(&src)
        .unwrap_err()
        .kind(),
      ErrorKind::UnknownCompactOption
    );
    assert_eq!(
      extended
        .instance_graph(false)
        .parse(&src)
        .unwrap_err()
        .kind(),
      ErrorKind::UnknownMetadata
    );
  }

  #[test]
  fn bounded_preamble_requires_literal_keys_and_blank_termination() {
    let extended = ParseOptions::extended();
    let prefix = source(
      "  instanceGraph: 1\n  compactLockfile: workspaceEdges, npmResolutions\n",
      "",
    );
    let p = extended.parse_preamble(&prefix).unwrap();
    assert_eq!(p.metadata().version, "8");
    assert_eq!(p.metadata().cache_key, "10");
    assert_eq!(p.instance_graph(), Some(InstanceGraphVersion::V1));
    assert!(p.compact().npm_resolutions());
    assert!(p.compact().workspace_edges());
    assert_eq!(p.body_offset(), prefix.len());
    for (malformed, kind) in [
      (
        prefix.replace("  cacheKey:", "  otherKey:"),
        ErrorKind::InvalidMetadata,
      ),
      (
        prefix.trim_end_matches('\n').to_owned(),
        ErrorKind::InvalidMetadata,
      ),
      (
        format!("{prefix}  indented: value\n"),
        ErrorKind::InvalidMetadata,
      ),
    ] {
      assert_eq!(
        extended.parse_preamble(&malformed).unwrap_err().kind(),
        kind
      );
    }
    let src = source("  instanceGraph: 1\n", "one@npm:1:\n  version: 1\n");
    assert_eq!(
      extended.parse_preamble(&src).unwrap().body_offset(),
      src.find("one@npm").unwrap()
    );
  }

  #[test]
  fn malformed_known_metadata_is_not_reported_as_unknown() {
    let options = ParseOptions::extended();
    for lines in [
      "  instanceGraph:\n",
      "  instanceGraph:1\n",
      "  compactLockfile:\n",
      "  compactLockfile:workspaceEdges\n",
    ] {
      let src = source(lines, "");
      let error = options.parse_preamble(&src).unwrap_err();
      assert_eq!(error.kind(), ErrorKind::InvalidMetadata, "{lines:?}");
      assert_eq!(error.offset(), src.find(lines).unwrap() + 2, "{lines:?}");
    }
    let src = source("  customKey:\n    nested: 1\n", "");
    let error = options.parse_preamble(&src).unwrap_err();
    assert_eq!(error.kind(), ErrorKind::UnknownMetadata);
    assert_eq!(error.offset(), src.find("customKey").unwrap());
    assert_eq!(error.detail(&src), "unknown __metadata key `customKey`");
    let truncated =
      format!("{HEADER}__metadata:\n  version: 8\n  cacheKey: 10\n  instanceGraph: 1");
    let error = options.parse_preamble(&truncated).unwrap_err();
    assert_eq!(error.kind(), ErrorKind::InvalidMetadata);
    assert_eq!(error.offset(), truncated.find("instanceGraph").unwrap());
  }

  #[test]
  #[allow(clippy::too_many_lines)]
  fn graph_blocks_are_borrowed_and_not_accepted_without_header() {
    let body = concat!(
      "\"@scope/app@workspace:packages/app\":\n",
      "  version: 1.0.0\n",
      "  originalDescriptors:\n",
      "    - \"@scope/app@workspace:^\"\n",
      "    - \"@scope/app@workspace:packages/app\"\n",
      "  dependencyOverrides:\n",
      "    dep: \"virtual:peer-1\"\n",
      "    dep: \"\"\n",
      "    \"@scope/pkg\": \"@scope/pkg@npm:2\"\n",
      "  virtuals:\n",
      "    peer-1:\n",
      "      dep: \"@scope/pkg@npm:2\"\n",
      "    peer-2: {}\n",
      "\n",
      "next@npm:2:\n",
      "  version: 2\n"
    );
    let src = source("  instanceGraph: 1\n", body);
    let lf = ParseOptions::extended().parse(&src).unwrap();
    assert_eq!(lf.len(), 2);
    assert_eq!(lf.remaining(), "");
    assert!(lf.has_instance_graph());
    let entry = lf.entry(crate::EntryId::new(0)).unwrap();
    assert_eq!(
      entry
        .original_descriptors()
        .iter()
        .map(|d| d.to_string())
        .collect::<Vec<_>>(),
      [
        "@scope/app@workspace:^",
        "@scope/app@workspace:packages/app"
      ]
    );
    let overrides = entry.dependency_overrides();
    assert_eq!(overrides.len(), 3);
    assert!(overrides.get("dep").unwrap().is_removed());
    assert!(matches!(
      overrides.get("@scope/pkg").unwrap().kind(),
      OverrideTargetKind::Locator(_)
    ));
    let virtuals = entry.virtuals();
    assert_eq!(virtuals.len(), 2);
    let id = overrides
      .iter()
      .next()
      .unwrap()
      .target()
      .as_virtual_id()
      .unwrap();
    assert_eq!(id.as_str(), "peer-1");
    assert_eq!(virtuals.iter().next().unwrap().id(), id);
    assert_eq!(
      virtuals.get(id).unwrap().get("dep").unwrap().as_str(),
      "@scope/pkg@npm:2"
    );
    assert!(virtuals.get("peer-2").unwrap().is_empty());
    assert!(
      lf.entry(crate::EntryId::new(1))
        .unwrap()
        .original_descriptors()
        .is_empty()
    );
    assert!(
      lf.entry(crate::EntryId::new(1))
        .unwrap()
        .dependency_overrides()
        .is_empty()
    );
    assert!(
      lf.entry(crate::EntryId::new(1))
        .unwrap()
        .virtuals()
        .is_empty()
    );
    assert_eq!(lf.__spills(), 0);

    let bytes = ParseOptions::extended()
      .parse_bytes(src.as_bytes())
      .unwrap();
    assert_eq!(
      bytes
        .entry(crate::EntryId::new(0))
        .unwrap()
        .virtuals()
        .len(),
      2
    );
    let starts = [
      src.find("  virtuals:").unwrap() + 3,
      src.find("next@npm:2").unwrap(),
    ];
    let split = Lockfile::parse(
      Source::Borrowed(&src),
      &mut Buffers::new(),
      Plan::Starts(&starts),
      ParseOptions::extended(),
    )
    .unwrap();
    assert_eq!(split.len(), lf.len());
    assert_eq!(
      split
        .entry(crate::EntryId::new(0))
        .unwrap()
        .dependency_overrides()
        .len(),
      3
    );
    assert!(
      split
        .entry(crate::EntryId::new(0))
        .unwrap()
        .virtuals()
        .get("peer-2")
        .unwrap()
        .is_empty()
    );

    let without_header = source("", body);
    for options in [ParseOptions::extended(), ParseOptions::standard()] {
      assert_eq!(
        options.parse(&without_header).unwrap_err().kind(),
        ErrorKind::UnknownProperty
      );
    }
  }
}
