//! Strict completeness checks, bounded diagnostics, and inspection reports.
//!
//! Completeness and diagnostic inspection run strictly *after* parallel scan
//! and stitch, so the hot scan loop remains unaffected and healthy lockfiles
//! incur zero extra allocations.

use crate::error::Error;
use crate::file::FileError;
use crate::lockfile::{Entries, Lockfile, Metadata};
use crate::record::{EntryId, MetadataBlock, SourceSpan};
use crate::view::EntryView;
use std::fmt;

/// Maximum number of retained diagnostics in a single [`Report`].
///
/// When more issues are encountered, the final slot records
/// [`DiagnosticKind::DiagnosticsTruncated`].
pub const MAX_DIAGNOSTICS: usize = 256;

/// Category of a lockfile inspection [`Diagnostic`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum DiagnosticKind {
  /// Unparsed trailing text remained after the last valid entry.
  MalformedTail,
  /// A duplicate `__metadata:` block appeared after the primary header block.
  DuplicateMetadata,
  /// An unknown entry property was encountered.
  UnknownProperty,
  /// An invalid `linkType` value was encountered.
  InvalidLinkType,
  /// An unknown `__metadata:` key was encountered.
  UnknownMetadata,
  /// Additional diagnostics were omitted after reaching [`MAX_DIAGNOSTICS`].
  DiagnosticsTruncated,
}

impl DiagnosticKind {
  /// Short static description of this diagnostic kind.
  #[must_use]
  pub const fn as_str(self) -> &'static str {
    match self {
      Self::MalformedTail => "malformed or unparsed trailing text",
      Self::DuplicateMetadata => "duplicate __metadata block",
      Self::UnknownProperty => "unknown package property",
      Self::InvalidLinkType => "invalid linkType value",
      Self::UnknownMetadata => "unknown __metadata key",
      Self::DiagnosticsTruncated => "additional diagnostics truncated",
    }
  }
}

/// One bounded diagnostic emitted in stable file order by [`Report`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Diagnostic {
  /// Diagnostic category.
  pub kind: DiagnosticKind,
  /// Primary physical byte span in the original lockfile source.
  pub at: SourceSpan,
  /// Optional related physical span (such as the first occurrence of a duplicate).
  pub related: Option<SourceSpan>,
}

impl fmt::Display for Diagnostic {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(
      f,
      "{} at bytes {}..{}",
      self.kind.as_str(),
      self.at.start(),
      self.at.end()
    )
  }
}

/// A parsed lockfile returned by inspection, which may be incomplete or contain
/// duplicate `__metadata:` blocks exposed for diagnostics.
pub struct PartialLockfile<'s> {
  lockfile: Lockfile<'s>,
  extra_metadata: Vec<SourceSpan>,
}

impl<'s> PartialLockfile<'s> {
  /// Wrap a lockfile with no extra metadata blocks.
  #[inline]
  pub(crate) const fn new(lockfile: Lockfile<'s>, extra_metadata: Vec<SourceSpan>) -> Self {
    Self {
      lockfile,
      extra_metadata,
    }
  }

  /// Borrow the underlying [`Lockfile`].
  #[inline]
  #[must_use]
  pub const fn lockfile(&self) -> &Lockfile<'s> {
    &self.lockfile
  }

  /// Unwrap the underlying [`Lockfile`], discarding any inspection metadata.
  #[inline]
  #[must_use]
  pub fn into_lockfile(self) -> Lockfile<'s> {
    self.lockfile
  }

  /// The lockfile source text.
  #[inline]
  #[must_use]
  pub fn source(&self) -> &str {
    self.lockfile.source()
  }

  /// Primary `__metadata:` version and cache key.
  #[inline]
  #[must_use]
  pub fn metadata(&self) -> Metadata<'_> {
    self.lockfile.metadata()
  }

  /// Every safely delimited `__metadata:` block in file order (the authoritative
  /// primary block followed by any duplicate blocks found during inspection).
  pub fn metadata_blocks(&self) -> impl ExactSizeIterator<Item = MetadataBlock<'_>> {
    let bytes = self.lockfile.source().as_bytes();
    let primary = self.lockfile.primary_metadata_span();
    let total = 1 + self.extra_metadata.len();
    (0..total).map(move |idx| {
      let span = if idx == 0 {
        primary
      } else {
        self.extra_metadata[idx - 1]
      };
      MetadataBlock {
        span,
        raw: span.slice_bytes(bytes).unwrap_or(&[]),
      }
    })
  }

  /// Number of parsed entries before the scan stopped.
  #[inline]
  #[must_use]
  pub const fn len(&self) -> usize {
    self.lockfile.len()
  }

  /// Whether zero entries were parsed.
  #[inline]
  #[must_use]
  pub const fn is_empty(&self) -> bool {
    self.lockfile.is_empty()
  }

  /// Parsed entries in file order.
  #[inline]
  #[must_use]
  pub fn entries(&self) -> Entries<'_> {
    self.lockfile.entries()
  }

  /// Look up one entry by its snapshot-scoped [`EntryId`].
  #[inline]
  #[must_use]
  pub fn entry(&self, id: EntryId) -> Option<EntryView<'_>> {
    self.lockfile.entry(id)
  }

  /// Byte offset where entry parsing stopped.
  #[inline]
  #[must_use]
  pub const fn entries_end(&self) -> usize {
    self.lockfile.entries_end()
  }

  /// Unparsed trailing text after trimming leading whitespace.
  #[inline]
  #[must_use]
  pub fn remaining(&self) -> &str {
    self.lockfile.remaining()
  }
}

impl fmt::Debug for PartialLockfile<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("PartialLockfile")
      .field("lockfile", &self.lockfile)
      .field("extra_metadata_blocks", &self.extra_metadata.len())
      .finish()
  }
}

/// Completeness and diagnostic inspection result for a lockfile parse.
///
/// Healthy lockfiles produce an empty [`Self::diagnostics`] vector and
/// `tail: None`, so [`Self::require_complete`] unwraps directly into [`Lockfile`].
pub struct Report<'s> {
  /// Parsed lockfile prefix (or full lockfile when complete).
  pub parsed: PartialLockfile<'s>,
  /// Bounded diagnostics in stable file order.
  pub diagnostics: Vec<Diagnostic>,
  /// Physical byte span of any unparsed trailing text, if present.
  pub tail: Option<SourceSpan>,
}

impl<'s> Report<'s> {
  /// Return `true` when the entire lockfile parsed with no trailing text and
  /// zero diagnostics.
  #[inline]
  #[must_use]
  pub fn is_complete(&self) -> bool {
    self.tail.is_none() && self.diagnostics.is_empty()
  }

  /// Require a complete, diagnostic-free lockfile.
  ///
  /// Returns `Ok(Lockfile)` when [`Self::is_complete`] is true, or `Err(self)`
  /// so the caller can inspect `diagnostics`, `tail`, and `parsed`.
  #[inline]
  pub fn require_complete(self) -> Result<Lockfile<'s>, Box<Self>> {
    if self.is_complete() {
      Ok(self.parsed.into_lockfile())
    } else {
      Err(Box::new(self))
    }
  }
}

impl fmt::Debug for Report<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Report")
      .field("parsed", &self.parsed)
      .field("diagnostics", &self.diagnostics)
      .field("tail", &self.tail)
      .finish()
  }
}

/// Push a diagnostic while enforcing [`MAX_DIAGNOSTICS`].
fn push_diagnostic(diagnostics: &mut Vec<Diagnostic>, diag: Diagnostic) {
  if diagnostics.len() + 1 < MAX_DIAGNOSTICS {
    diagnostics.push(diag);
  } else if diagnostics.len() + 1 == MAX_DIAGNOSTICS {
    diagnostics.push(Diagnostic {
      kind: DiagnosticKind::DiagnosticsTruncated,
      at: diag.at,
      related: None,
    });
  }
}

/// Safely delimit one duplicate `__metadata:\n` block starting at `start`,
/// returning its exclusive end offset if it forms a valid indented block.
fn delimit_duplicate_metadata(b: &[u8], start: usize) -> Option<usize> {
  let rest = b.get(start..)?;
  if !rest.starts_with(b"__metadata:\n") {
    return None;
  }
  let mut p = start + b"__metadata:\n".len();
  while b.get(p..p + 2) == Some(b"  ") {
    let line_start = p + 2;
    let line_end = memchr::memchr(b'\n', b.get(line_start..)?)? + line_start;
    // Require a `key: value` colon on each indented metadata line.
    let colon = memchr::memchr(b':', &b[line_start..line_end])?;
    if b.get(line_start + colon + 1) != Some(&b' ') {
      return None;
    }
    p = line_end + 1;
  }
  while b.get(p) == Some(&b'\n') {
    p += 1;
  }
  Some(p)
}

/// Run post-stitch completeness and diagnostic inspection on `lockfile`.
///
/// On a complete lockfile (`remaining().is_empty()`), this allocates nothing
/// and returns immediately.
pub fn inspect_lockfile(lockfile: Lockfile<'_>) -> Report<'_> {
  if lockfile.remaining().is_empty() {
    return Report {
      parsed: PartialLockfile::new(lockfile, Vec::new()),
      diagnostics: Vec::new(),
      tail: None,
    };
  }

  let primary_span = lockfile.primary_metadata_span();
  let mut extra_metadata = Vec::new();
  let mut diagnostics = Vec::new();
  let mut tail = None;

  {
    let b = lockfile.source().as_bytes();
    let mut pos = lockfile.entries_end();

    loop {
      let rest = b.get(pos..).unwrap_or(&[]);
      let trimmed = rest.trim_ascii_start();
      if trimmed.is_empty() {
        break;
      }
      let next_start = b.len() - trimmed.len();
      if let Some(meta_end) = delimit_duplicate_metadata(b, next_start) {
        let span = SourceSpan::from_offsets(next_start, meta_end);
        extra_metadata.push(span);
        push_diagnostic(
          &mut diagnostics,
          Diagnostic {
            kind: DiagnosticKind::DuplicateMetadata,
            at: span,
            related: Some(primary_span),
          },
        );
        pos = meta_end;
        continue;
      }
      let tail_span = SourceSpan::from_offsets(pos, b.len());
      push_diagnostic(
        &mut diagnostics,
        Diagnostic {
          kind: DiagnosticKind::MalformedTail,
          at: tail_span,
          related: None,
        },
      );
      tail = Some(tail_span);
      break;
    }
  }

  Report {
    parsed: PartialLockfile::new(lockfile, extra_metadata),
    diagnostics,
    tail,
  }
}

/// Error returned by strict parsing ([`crate::ParseOptions::parse_strict`] and
/// [`crate::ParseOptions::parse_bytes_strict`]).
pub enum StrictError<'s> {
  /// A fatal parse error prevented scanning the lockfile.
  Parse(Error),
  /// The lockfile parsed partially, but failed strict completeness checks
  /// (unparsed trailing text or duplicate `__metadata:` blocks).
  Incomplete(Box<Report<'s>>),
}

impl fmt::Debug for StrictError<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Parse(e) => f.debug_tuple("Parse").field(e).finish(),
      Self::Incomplete(r) => f.debug_tuple("Incomplete").field(r).finish(),
    }
  }
}

impl fmt::Display for StrictError<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Parse(e) => fmt::Display::fmt(e, f),
      Self::Incomplete(r) => {
        if let Some(first) = r.diagnostics.first() {
          write!(f, "incomplete lockfile: {first}")
        } else {
          f.write_str("incomplete lockfile")
        }
      }
    }
  }
}

impl std::error::Error for StrictError<'_> {
  fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
    match self {
      Self::Parse(e) => Some(e),
      Self::Incomplete(_) => None,
    }
  }
}

impl From<Error> for StrictError<'_> {
  #[inline]
  fn from(e: Error) -> Self {
    Self::Parse(e)
  }
}

/// Error returned by [`crate::ParseOptions::parse_file_strict`] and
/// [`crate::ParseOptions::parse_file_strict_with`].
pub enum StrictFileError {
  /// Reading, memory-mapping, UTF-8 validation, or fatal lockfile parsing failed.
  File(FileError),
  /// The lockfile parsed partially, but failed strict completeness checks
  /// (unparsed trailing text or duplicate `__metadata:` blocks).
  Incomplete(Box<Report<'static>>),
}

impl fmt::Debug for StrictFileError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::File(e) => f.debug_tuple("File").field(e).finish(),
      Self::Incomplete(r) => f.debug_tuple("Incomplete").field(r).finish(),
    }
  }
}

impl fmt::Display for StrictFileError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::File(e) => fmt::Display::fmt(e, f),
      Self::Incomplete(r) => {
        if let Some(first) = r.diagnostics.first() {
          write!(f, "incomplete lockfile: {first}")
        } else {
          f.write_str("incomplete lockfile")
        }
      }
    }
  }
}

impl std::error::Error for StrictFileError {
  fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
    match self {
      Self::File(e) => Some(e),
      Self::Incomplete(_) => None,
    }
  }
}

impl From<FileError> for StrictFileError {
  #[inline]
  fn from(e: FileError) -> Self {
    Self::File(e)
  }
}
