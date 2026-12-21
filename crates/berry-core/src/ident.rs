//! Package names, descriptors, ranges, references, locators, and lazy patch grammar.
//!
//! Types from
//! <https://github.com/yarnpkg/berry/blob/master/packages/yarnpkg-core/sources/types.ts#L19>.
//! Views are `Copy` and borrow the lockfile text without allocation; only
//! percent-decoded patch components allocate when `%` escapes are present.

mod bindings;
mod decoded_locator;
mod patch;
mod patch_base;
mod path_reference;
mod percent;
mod reference;
mod simd;

pub use bindings::{BindingKey, BindingParam, BindingValue, Bindings};
pub use decoded_locator::DecodedLocator;
pub use patch::{
  MAX_PATCH_DEPTH, OwnedPatchLayer, Patch, PatchChain, PatchDescriptor, PatchParam, PatchSpec,
  PatchSpecKind, PatchSpecs, package_name_from_key,
};
pub use patch_base::{PatchBase, PatchBaseBytes};
pub use path_reference::{PathReference, ReferencePath};
pub use percent::{percent_decode, percent_decode_query};
pub use reference::{MAX_VIRTUAL_DEPTH, NpmAlias, Reference, Virtual, WorkspaceSelector};

use crate::graph::WorkspacePath;
use crate::record::{ByteLen, MAX_INPUT_LEN, ResProto};
use std::cmp::Ordering;
use std::fmt;
use std::hash::{Hash, Hasher};

/// Kind of syntax error returned when strictly parsing Yarn descriptors,
/// locators, references, aliases, or patch specifiers.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum SyntaxErrorKind {
  /// Input string is empty.
  EmptyInput,
  /// Missing `@` separator between package ident and reference/range.
  MissingSeparator,
  /// Unexpected extra `@` separator at the start of the reference/range.
  ExtraSeparator,
  /// Package ident is empty.
  EmptyIdent,
  /// Package ident is malformed (invalid scope, whitespace, or forbidden characters).
  InvalidIdent,
  /// Reference or range after `@` is empty.
  EmptyReference,
  /// Malformed `virtual:<id>#<inner>` reference.
  InvalidVirtual,
  /// Nested `virtual:` reference exceeded [`MAX_VIRTUAL_DEPTH`].
  VirtualDepthExceeded,
  /// Malformed `patch:<source>#<selector>` reference.
  InvalidPatch,
  /// Invalid `%XX` percent-encoding or decoded non-UTF-8 byte sequence.
  InvalidPercentEncoding,
  /// Nested `patch:` source exceeded [`MAX_PATCH_DEPTH`].
  PatchDepthExceeded,
  /// Malformed `npm:<target>@<range>` alias selector.
  InvalidAlias,
  /// Malformed `::` reference binding or empty `link:`/`portal:` path.
  InvalidBinding,
}

impl SyntaxErrorKind {
  /// Short static description of this syntax error kind.
  #[must_use]
  pub const fn as_str(self) -> &'static str {
    match self {
      Self::EmptyInput => "empty Yarn syntax input",
      Self::MissingSeparator => "missing `@` separator between ident and reference",
      Self::ExtraSeparator => "unexpected extra `@` separator before reference",
      Self::EmptyIdent => "empty package ident",
      Self::InvalidIdent => "invalid package ident",
      Self::EmptyReference => "empty package reference",
      Self::InvalidVirtual => "invalid `virtual:` reference",
      Self::VirtualDepthExceeded => "nested `virtual:` depth limit exceeded",
      Self::InvalidPatch => "invalid `patch:` reference",
      Self::InvalidPercentEncoding => "invalid percent-encoding",
      Self::PatchDepthExceeded => "nested `patch:` depth limit exceeded",
      Self::InvalidAlias => "invalid `npm:` alias reference",
      Self::InvalidBinding => "invalid `::` reference binding",
    }
  }
}

/// Compact syntax error produced by Yarn descriptor, locator, and patch parsers.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SyntaxError {
  kind: SyntaxErrorKind,
  offset: usize,
}

impl SyntaxError {
  /// Construct a syntax error at byte `offset`.
  #[inline]
  #[must_use]
  pub const fn new(kind: SyntaxErrorKind, offset: usize) -> Self {
    Self { kind, offset }
  }

  /// The syntax error category.
  #[inline]
  #[must_use]
  pub const fn kind(self) -> SyntaxErrorKind {
    self.kind
  }

  /// Byte offset within the parsed string where the syntax error occurred.
  #[inline]
  #[must_use]
  pub const fn offset(self) -> usize {
    self.offset
  }
}

impl fmt::Display for SyntaxError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "{} at byte offset {}", self.kind.as_str(), self.offset)
  }
}

impl std::error::Error for SyntaxError {}

/// Split a package name into scope and name.
///
/// A name that starts with `@` and contains a `/` is scoped, with the scope
/// running up to the first `/` (`"@babel/code-frame"` -> `(Some("@babel"),
/// "code-frame")`); anything else is unscoped and the name is the whole text
/// (`"@noslash"` -> `(None, "@noslash")`).
#[inline]
#[must_use]
pub fn split_name(full: &str) -> (Option<&str>, &str) {
  let b = full.as_bytes();
  if b.first() == Some(&b'@')
    && let Some(i) = memchr::memchr(b'/', &b[1..])
  {
    // `1 + i` is the ASCII '/', so both slices are on char boundaries.
    return (Some(&full[..=i]), &full[i + 2..]);
  }
  (None, full)
}

use simd::{CLASS_NON_ASCII, CLASS_VALID, IDENT_BYTE_CLASS};

/// Fast check that a non-empty segment is neither `"."` nor `".."`.
#[inline]
const fn is_dot_segment(bytes: &[u8]) -> bool {
  (bytes.len() == 1 && bytes[0] == b'.')
    || (bytes.len() == 2 && bytes[0] == b'.' && bytes[1] == b'.')
}

/// Validate a single package ident segment (scope body or package name).
///
/// Rejects empty segments, `.` and `..`, ASCII control/whitespace/delimiter
/// bytes, and non-ASCII Unicode whitespace or C1 control characters
/// (`0x80..=0x9F`). Uses a single-pass ASCII fast path.
#[inline]
fn is_valid_ident_segment(seg: &str) -> bool {
  let bytes = seg.as_bytes();
  if bytes.is_empty() || is_dot_segment(bytes) {
    return false;
  }
  let mut has_non_ascii = false;
  for &b in bytes {
    match IDENT_BYTE_CLASS[b as usize] {
      CLASS_VALID => {}
      CLASS_NON_ASCII => has_non_ascii = true,
      _ => return false,
    }
  }
  if !has_non_ascii {
    return true;
  }
  !seg.chars().any(|c| c.is_whitespace() || c.is_control())
}

/// A package name as written in the lockfile: `@scope/name` or `name`.
///
/// [`scope`](Self::scope) and [`name`](Self::name) split it via [`split_name`].
/// Equality and hashing use the full text; ordering is by `(scope, name)` with
/// unscoped names first.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Ident<'a> {
  full: &'a str,
}

impl<'a> Ident<'a> {
  /// Wrap an already-sliced full name (`@scope/name` or `name`).
  #[inline]
  #[must_use]
  pub const fn new(full: &'a str) -> Self {
    Self { full }
  }

  /// Strictly parse and validate a package ident (`@scope/name` or `name`).
  ///
  /// Uses a tight scalar LUT loop for short idents (`< 16` bytes) and 16-byte
  /// SSE2/NEON SIMD (with single-mask reuse for scoped idents) for longer idents.
  #[inline]
  pub fn parse(raw: &'a str) -> Result<Self, SyntaxError> {
    let b = raw.as_bytes();
    let len = b.len();
    if len == 0 {
      return Err(SyntaxError::new(SyntaxErrorKind::EmptyIdent, 0));
    }
    if b[0] == b'@' {
      if let Some(chunk) = b.get(1..).and_then(<[u8]>::first_chunk::<16>) {
        let mask0 = simd::non_valid_mask_16(chunk);
        if mask0 != 0 {
          let tz1 = mask0.trailing_zeros() as usize;
          let slash = 1 + tz1;
          if b[slash] == b'/' && tz1 > 0 && !is_dot_segment(&b[1..slash]) {
            let rem_mask = mask0 & !(1u32 << tz1);
            if rem_mask == 0
              && simd::scan_valid_from(b, 17) == len
              && len > slash + 1
              && !is_dot_segment(&b[slash + 1..len])
            {
              return Ok(Self { full: raw });
            }
          }
        } else {
          let slash = simd::scan_valid_from(b, 17);
          if slash < len
            && b[slash] == b'/'
            && simd::scan_valid_from(b, slash + 1) == len
            && len > slash + 1
            && !is_dot_segment(&b[slash + 1..len])
          {
            return Ok(Self { full: raw });
          }
        }
      } else {
        let slash = simd::scan_valid_scalar(b, 1);
        if slash < len && b[slash] == b'/' {
          let scope_bytes = &b[1..slash];
          if !scope_bytes.is_empty() && !is_dot_segment(scope_bytes) {
            let end = simd::scan_valid_scalar(b, slash + 1);
            if end == len {
              let name_bytes = &b[slash + 1..len];
              if !name_bytes.is_empty() && !is_dot_segment(name_bytes) {
                return Ok(Self { full: raw });
              }
            }
          }
        }
      }
    } else if len >= 16 {
      if simd::scan_valid_from(b, 0) == len {
        return Ok(Self { full: raw });
      }
    } else if simd::scan_valid_scalar(b, 0) == len && !is_dot_segment(b) {
      return Ok(Self { full: raw });
    }
    Self::parse_slow(raw)
  }

  #[cold]
  fn parse_slow(raw: &'a str) -> Result<Self, SyntaxError> {
    if let Some(rest) = raw.strip_prefix('@') {
      let Some((scope_name, pkg_name)) = rest.split_once('/') else {
        return Err(SyntaxError::new(SyntaxErrorKind::InvalidIdent, 0));
      };
      if !is_valid_ident_segment(scope_name) || !is_valid_ident_segment(pkg_name) {
        return Err(SyntaxError::new(SyntaxErrorKind::InvalidIdent, 0));
      }
      Ok(Self { full: raw })
    } else if is_valid_ident_segment(raw) {
      Ok(Self { full: raw })
    } else {
      Err(SyntaxError::new(SyntaxErrorKind::InvalidIdent, 0))
    }
  }

  /// The full name as written, e.g. `"@babel/core"` or `"lodash"` (quotes
  /// stripped).
  #[inline]
  #[must_use]
  pub const fn as_str(&self) -> &'a str {
    self.full
  }

  /// The scope including its `@`, e.g. `Some("@babel")` for `@babel/core`.
  #[inline]
  #[must_use]
  pub fn scope(&self) -> Option<&'a str> {
    split_name(self.full).0
  }

  /// The name without the scope, e.g. `"core"` for `@babel/core`.
  #[inline]
  #[must_use]
  pub fn name(&self) -> &'a str {
    split_name(self.full).1
  }

  /// `(scope, name)` in one split.
  #[inline]
  #[must_use]
  pub fn parts(&self) -> (Option<&'a str>, &'a str) {
    split_name(self.full)
  }
}

impl Ord for Ident<'_> {
  fn cmp(&self, other: &Self) -> Ordering {
    self.parts().cmp(&other.parts())
  }
}

impl PartialOrd for Ident<'_> {
  fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
    Some(self.cmp(other))
  }
}

impl fmt::Display for Ident<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.full)
  }
}

impl fmt::Debug for Ident<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let (scope, name) = self.parts();
    f.debug_struct("Ident")
      .field("scope", &scope)
      .field("name", &name)
      .finish()
  }
}

impl AsRef<str> for Ident<'_> {
  fn as_ref(&self) -> &str {
    self.full
  }
}

/// Known protocols supported by Yarn descriptors and locators.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum Protocol {
  /// No explicit `protocol:` prefix (e.g. `^1.2.3`, `*`, `1.0.0`).
  Implicit,
  /// Standard npm registry range or version (`npm:...`).
  Npm,
  /// Local workspace relative path or semver range (`workspace:...`).
  Workspace,
  /// Virtual peer-dependency wrapper (`virtual:<id>#<inner>`).
  Virtual,
  /// Applied package patch (`patch:...`).
  Patch,
  /// Raw symlink to a local path (`link:...`).
  Link,
  /// Directory tree mounted without copying (`portal:...`).
  Portal,
  /// Tarball or directory copy from disk (`file:...`).
  File,
  /// Git repository reference (`git:...`, `git+ssh:...`, `git+https:...`).
  Git,
  /// Generator script executed at fetch time (`exec:...`).
  Exec,
  /// Unrecognized explicit `scheme:` prefix (e.g. `https:`, `github:`, `jsr:`).
  Other,
}

impl Protocol {
  /// Classify the leading protocol of a raw reference or range string.
  #[inline]
  #[must_use]
  pub fn classify(raw: &str) -> Self {
    Reference::new(raw).protocol()
  }
}

/// Effective protocol classification after unwrapping `virtual:` wrappers.
///
/// Unlike returning `Option<Protocol>` and overloading [`Protocol::Virtual`],
/// malformed or overly deep `virtual:` wrappers are represented explicitly.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ProtocolHint {
  /// Valid effective non-virtual protocol after unwrapping 0..=[`MAX_VIRTUAL_DEPTH`]
  /// `virtual:<id>#` layers.
  Protocol(Protocol),
  /// A `virtual:` layer was malformed (missing `#`, empty id, or empty inner reference).
  MalformedVirtual,
  /// More than [`MAX_VIRTUAL_DEPTH`] nested `virtual:` layers were encountered.
  VirtualDepthExceeded,
}

impl ProtocolHint {
  /// Return the effective [`Protocol`] when valid, or `None` for malformed or
  /// overly deep `virtual:` wrappers.
  #[inline]
  #[must_use]
  pub const fn protocol(self) -> Option<Protocol> {
    match self {
      Self::Protocol(p) => Some(p),
      Self::MalformedVirtual | Self::VirtualDepthExceeded => None,
    }
  }

  /// Return `true` when a `virtual:` wrapper was malformed or exceeded [`MAX_VIRTUAL_DEPTH`].
  #[inline]
  #[must_use]
  pub const fn is_virtual_error(self) -> bool {
    matches!(self, Self::MalformedVirtual | Self::VirtualDepthExceeded)
  }
}

/// The range of a descriptor (`npm:^1.2.3`, `workspace:.`, `*`, ...), split
/// at its first `:` into protocol and selector.
///
/// Every accessor returns slices of the lockfile (`&'a str`), not of the
/// `Range` value, so a `Range` can be built on demand and dropped.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Range<'a> {
  raw: &'a str,
  /// Index of the first `:` in `raw`.
  sep: Option<usize>,
}

impl<'a> Range<'a> {
  /// Create a `Range` from a raw string slice like `"npm:^1.2.3"` or `"*"`.
  #[inline]
  #[must_use]
  pub fn from_raw(raw: &'a str) -> Self {
    Self {
      raw,
      sep: Reference::new(raw).protocol_sep(),
    }
  }

  /// The raw range string as stored in the lockfile.
  #[inline]
  #[must_use]
  pub const fn raw(&self) -> &'a str {
    self.raw
  }

  /// View this range as a typed [`Reference`].
  #[inline]
  #[must_use]
  pub const fn as_reference(&self) -> Reference<'a> {
    Reference::new(self.raw)
  }

  /// The protocol substring if present (e.g. `"npm"`, `"workspace"`, `"patch"`).
  #[inline]
  #[must_use]
  pub fn protocol_str(&self) -> Option<&'a str> {
    self.sep.map(|i| &self.raw[..i])
  }

  /// The selector part (e.g. `"^1.2.3"`, `"packages/a"`, or the full raw when
  /// no protocol prefix is present).
  #[inline]
  #[must_use]
  pub fn selector(&self) -> &'a str {
    self.sep.map_or(self.raw, |i| &self.raw[i + 1..])
  }

  /// Returns a protocol classification without allocations.
  #[inline]
  #[must_use]
  pub fn protocol(&self) -> Protocol {
    self.as_reference().protocol()
  }

  fn selector_if(&self, p: Protocol) -> Option<&'a str> {
    (self.protocol() == p).then(|| self.selector())
  }

  /// If protocol is npm, returns the semver range selector (e.g. `"^1.2.3"`).
  #[must_use]
  pub fn as_npm_range(&self) -> Option<&'a str> {
    self.selector_if(Protocol::Npm)
  }

  /// If protocol is workspace, classify it as a [`WorkspaceSelector`].
  #[must_use]
  pub fn workspace_selector(&self) -> Option<WorkspaceSelector<'a>> {
    self.as_reference().workspace_selector()
  }

  /// If protocol is workspace and the selector names a directory path (never
  /// `workspace:^` or another semver range), returns the validated
  /// [`WorkspacePath`].
  #[inline]
  #[must_use]
  pub fn workspace_path(&self) -> Option<WorkspacePath<'a>> {
    match self.workspace_selector()? {
      WorkspaceSelector::Path(path) => Some(path),
      WorkspaceSelector::Range(_) => None,
    }
  }

  /// Compare two ranges for equality after normalizing an implicit `"npm:"`
  /// prefix (e.g. `"^1.2.3"` equals `"npm:^1.2.3"`, while `"workspace:^"` does
  /// not equal `"^"`).
  #[inline]
  #[must_use]
  pub fn normalized_eq(&self, other: &Range<'_>) -> bool {
    self.as_reference().normalized_eq(other.as_reference())
  }

  /// If protocol is link, returns the target path (with any `::` bindings stripped).
  #[must_use]
  pub fn as_link_path(&self) -> Option<&'a str> {
    self
      .as_reference()
      .link()
      .ok()
      .flatten()
      .map(|p| p.path().as_str())
  }

  /// If protocol is file, returns the target path (with any `::` bindings stripped).
  #[must_use]
  pub fn as_file_path(&self) -> Option<&'a str> {
    self
      .as_reference()
      .file()
      .ok()
      .flatten()
      .map(|p| p.path().as_str())
  }

  /// If protocol is portal, returns the target path (with any `::` bindings stripped).
  #[must_use]
  pub fn as_portal_path(&self) -> Option<&'a str> {
    self
      .as_reference()
      .portal()
      .ok()
      .flatten()
      .map(|p| p.path().as_str())
  }

  /// If protocol is exec, returns the command string.
  #[must_use]
  pub fn as_exec_command(&self) -> Option<&'a str> {
    self.selector_if(Protocol::Exec)
  }

  /// If protocol is git, returns `(url, optional fragment)` where fragment is after `#`.
  #[must_use]
  pub fn as_git_url_and_fragment(&self) -> Option<(&'a str, Option<&'a str>)> {
    match self.protocol() {
      Protocol::Git => {
        let raw = self.raw();
        raw.find('#').map_or(Some((raw, None)), |pos| {
          Some((&raw[..pos], Some(&raw[pos + 1..])))
        })
      }
      _ => None,
    }
  }

  /// If protocol is patch, returns `(inner, optional source)` split at `#`.
  #[must_use]
  pub fn as_patch_inner_and_source(&self) -> Option<(&'a str, Option<&'a str>)> {
    match self.protocol() {
      Protocol::Patch => {
        let sel = self.selector();
        sel.find('#').map_or(Some((sel, None)), |pos| {
          Some((&sel[..pos], Some(&sel[pos + 1..])))
        })
      }
      _ => None,
    }
  }
}

impl fmt::Debug for Range<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Range")
      .field("raw", &self.raw)
      .field("protocol_sep_index", &self.sep)
      .finish()
  }
}

impl fmt::Display for Range<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.raw)
  }
}

/// Strictly split `raw` into `(ident, reference, at)` at its package-level `@`
/// separator in a single pass using 16-byte SSE2/NEON SIMD with mask reuse for
/// scoped idents.
#[inline]
pub(crate) fn split_ident_and_ref_strict(
  raw: &str,
) -> Result<(Ident<'_>, &str, usize), SyntaxError> {
  let b = raw.as_bytes();
  let len = b.len();
  if len == 0 {
    return Err(SyntaxError::new(SyntaxErrorKind::EmptyInput, 0));
  }
  if b[0] == b'@' {
    if let Some(chunk) = b.get(1..).and_then(<[u8]>::first_chunk::<16>) {
      let mask0 = simd::non_valid_mask_16(chunk);
      if mask0 != 0 {
        let tz1 = mask0.trailing_zeros() as usize;
        let slash = 1 + tz1;
        if b[slash] == b'/' && tz1 > 0 && !is_dot_segment(&b[1..slash]) {
          let rem_mask = mask0 & !(1u32 << tz1);
          let at = if rem_mask != 0 {
            1 + rem_mask.trailing_zeros() as usize
          } else {
            simd::scan_valid_from(b, 17)
          };
          if at < len && b[at] == b'@' {
            let name_bytes = &b[slash + 1..at];
            if !name_bytes.is_empty() && !is_dot_segment(name_bytes) {
              return finish_split_ref(raw, b, at);
            }
          }
        }
      } else {
        let slash = simd::scan_valid_from(b, 17);
        if slash < len && b[slash] == b'/' {
          let at = simd::scan_valid_from(b, slash + 1);
          if at < len && b[at] == b'@' {
            let name_bytes = &b[slash + 1..at];
            if !name_bytes.is_empty() && !is_dot_segment(name_bytes) {
              return finish_split_ref(raw, b, at);
            }
          }
        }
      }
    } else {
      let slash = simd::scan_valid_scalar(b, 1);
      if slash < len && b[slash] == b'/' {
        let scope_bytes = &b[1..slash];
        if !scope_bytes.is_empty() && !is_dot_segment(scope_bytes) {
          let at = simd::scan_valid_scalar(b, slash + 1);
          if at < len && b[at] == b'@' {
            let name_bytes = &b[slash + 1..at];
            if !name_bytes.is_empty() && !is_dot_segment(name_bytes) {
              return finish_split_ref(raw, b, at);
            }
          }
        }
      }
    }
  } else {
    let at = simd::scan_valid_from(b, 0);
    if at < len && b[at] == b'@' && at > 0 && !is_dot_segment(&b[..at]) {
      return finish_split_ref(raw, b, at);
    }
  }
  split_ident_and_ref_slow(raw)
}

#[inline]
fn finish_split_ref<'a>(
  raw: &'a str,
  b: &[u8],
  at: usize,
) -> Result<(Ident<'a>, &'a str, usize), SyntaxError> {
  let ref_start = at + 1;
  if ref_start == b.len() {
    return Err(SyntaxError::new(SyntaxErrorKind::EmptyReference, ref_start));
  }
  if b[ref_start] == b'@' {
    return Err(SyntaxError::new(SyntaxErrorKind::ExtraSeparator, ref_start));
  }
  Ok((Ident::new(&raw[..at]), &raw[ref_start..], at))
}

#[cold]
fn split_ident_and_ref_slow(raw: &str) -> Result<(Ident<'_>, &str, usize), SyntaxError> {
  let b = raw.as_bytes();
  let at = if b[0] == b'@' {
    let Some(slash) = memchr::memchr(b'/', b) else {
      return Err(SyntaxError::new(SyntaxErrorKind::InvalidIdent, 0));
    };
    let Some(rel_at) = memchr::memchr(b'@', &b[slash + 1..]) else {
      return Err(SyntaxError::new(
        SyntaxErrorKind::MissingSeparator,
        raw.len(),
      ));
    };
    slash + 1 + rel_at
  } else {
    memchr::memchr(b'@', b)
      .ok_or_else(|| SyntaxError::new(SyntaxErrorKind::MissingSeparator, raw.len()))?
  };
  let ident = Ident::parse_slow(&raw[..at])?;
  let rest = &raw[at + 1..];
  if rest.is_empty() {
    return Err(SyntaxError::new(SyntaxErrorKind::EmptyReference, at + 1));
  }
  if rest.starts_with('@') {
    return Err(SyntaxError::new(SyntaxErrorKind::ExtraSeparator, at + 1));
  }
  Ok((ident, rest, at))
}

/// Leniently locate the reference suffix of `raw` even when the ident is malformed,
/// so `protocol_hint()` never silently drops a patch-shaped resolution.
fn lenient_reference(raw: &str) -> Option<&str> {
  let b = raw.as_bytes();
  let at = if b.first() == Some(&b'@') {
    memchr::memchr(b'/', b)
      .and_then(|sl| memchr::memchr(b'@', &b[sl + 1..]).map(|i| sl + 1 + i))
      .or_else(|| memchr::memchr(b'@', b.get(1..)?).map(|i| i + 1))
  } else {
    memchr::memchr(b'@', b)
  }?;
  let rest = raw[at + 1..].trim_start_matches('@');
  (!rest.is_empty()).then_some(rest)
}

/// A descriptor: an [`Ident`] plus a range, e.g. `@babel/core@npm:^7.0.0`
/// (an entry key) or `"@babel/core": "npm:^7.0.0"` (a dependency line).
///
/// Equality and hashing compare the ident and the range text.
#[derive(Clone, Copy)]
pub struct Descriptor<'a> {
  /// Lockfile text from the start of the name to the end of the range.
  text: &'a str,
  /// Byte length of the name at the start of `text`.
  name_len: ByteLen,
  /// Byte offset of the range within `text` (`>= name_len`).
  range_offset: ByteLen,
}

impl<'a> Descriptor<'a> {
  /// Construct from `text` spanning from the name's start to the range's end,
  /// where the name occupies `text[..name_len]` and the range `text[range_offset..]`.
  #[inline]
  pub(crate) fn from_text(text: &'a str, name_len: ByteLen, range_offset: ByteLen) -> Self {
    debug_assert!(name_len <= range_offset);
    debug_assert!(range_offset.as_usize() <= text.len());
    Self {
      text,
      name_len,
      range_offset,
    }
  }

  /// Strictly parse a standalone descriptor string (`<ident>@<range>`).
  pub fn parse(raw: &'a str) -> Result<Self, SyntaxError> {
    if raw.len() > MAX_INPUT_LEN {
      return Err(SyntaxError::new(SyntaxErrorKind::InvalidIdent, 0));
    }
    let (_, _, at) = split_ident_and_ref_strict(raw)?;
    Ok(Self {
      text: raw,
      name_len: ByteLen::from_usize(at),
      range_offset: ByteLen::from_usize(at + 1),
    })
  }

  /// The name (`@scope/name` or `name`).
  #[inline]
  #[must_use]
  pub fn ident(&self) -> Ident<'a> {
    Ident::new(self.text.get(..self.name_len.as_usize()).unwrap_or(""))
  }

  /// The raw range string, e.g. `"npm:^1.0.0"`.
  #[inline]
  #[must_use]
  pub fn range(&self) -> &'a str {
    self.text.get(self.range_offset.as_usize()..).unwrap_or("")
  }

  /// View the range as a typed [`Reference`].
  #[inline]
  #[must_use]
  pub fn reference(&self) -> Reference<'a> {
    Reference::new(self.range())
  }

  /// The range split into protocol and selector.
  #[inline]
  #[must_use]
  pub fn range_struct(&self) -> Range<'a> {
    Range::from_raw(self.range())
  }

  /// Return `true` if this descriptor's range matches `range` after normalizing
  /// an implicit `"npm:"` prefix (e.g. `"^1.2.3"` matches `"npm:^1.2.3"`).
  #[inline]
  #[must_use]
  pub fn matches_range(&self, range: &str) -> bool {
    self.reference().matches_range(range)
  }

  /// The descriptor exactly as written, `name@range`, when name and range are
  /// adjacent in the lockfile: always for entry descriptors (the key line),
  /// never for dependency lines (`name: range`). Same text as
  /// [`Display`](fmt::Display), without allocating.
  #[inline]
  #[must_use]
  pub fn raw(&self) -> Option<&'a str> {
    let n = self.name_len.as_usize();
    (self.range_offset.as_usize() == n + 1 && self.text.as_bytes().get(n) == Some(&b'@'))
      .then_some(self.text)
  }
}

impl PartialEq for Descriptor<'_> {
  fn eq(&self, other: &Self) -> bool {
    self.ident() == other.ident() && self.range() == other.range()
  }
}

impl Eq for Descriptor<'_> {}

impl Hash for Descriptor<'_> {
  fn hash<H: Hasher>(&self, state: &mut H) {
    self.ident().hash(state);
    self.range().hash(state);
  }
}

/// `name@range`, Yarn's `stringifyDescriptor`.
impl fmt::Display for Descriptor<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self.raw() {
      Some(raw) => f.write_str(raw),
      None => write!(f, "{}@{}", self.ident().as_str(), self.range()),
    }
  }
}

impl fmt::Debug for Descriptor<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Descriptor")
      .field("ident", &self.ident())
      .field("range", &self.range_struct())
      .finish()
  }
}

/// An ident plus the reference of exactly one package: `lodash@npm:4.17.21`.
///
/// Unlike a descriptor's range, a reference matches one package.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Locator<'a> {
  ident: Ident<'a>,
  reference: Reference<'a>,
}

impl<'a> Locator<'a> {
  /// Create a new `Locator` from an [`Ident`] and a reference string.
  #[inline]
  #[must_use]
  pub const fn new(ident: Ident<'a>, reference: &'a str) -> Self {
    Self {
      ident,
      reference: Reference::new(reference),
    }
  }

  /// Strictly parse a locator string (`<ident>@<reference>`), validating the
  /// ident and rejecting missing or extra `@` separators and empty references.
  pub fn parse(raw: &'a str) -> Result<Self, SyntaxError> {
    let (ident, reference, _) = split_ident_and_ref_strict(raw)?;
    Ok(Self::new(ident, reference))
  }

  /// Returns the [`Ident`] of the locator (e.g. `@scope/package`).
  #[inline]
  #[must_use]
  pub const fn ident(self) -> Ident<'a> {
    self.ident
  }

  /// Returns the typed [`Reference`] of the locator (e.g. `npm:1.2.3`).
  #[inline]
  #[must_use]
  pub const fn reference(self) -> Reference<'a> {
    self.reference
  }

  /// Returns the raw reference string of the locator (e.g. `"npm:1.2.3"`).
  #[inline]
  #[must_use]
  pub const fn reference_str(self) -> &'a str {
    self.reference.as_str()
  }

  /// Leniently split a `resolution` value (quotes already stripped) into a
  /// locator at the first `@` (or after `/` for scoped names), trimming
  /// leading `@`s from the reference. Prefer [`Self::parse`] for strict validation.
  #[inline]
  #[must_use]
  pub fn from_resolution(raw: &'a str) -> Option<Self> {
    let b = raw.as_bytes();
    let at = if b.first() == Some(&b'@') {
      memchr::memchr(b'/', b).and_then(|sl| memchr::memchr(b'@', &b[sl..]).map(|i| sl + i))
    } else {
      memchr::memchr(b'@', b)
    }?;
    let (name, reference) = raw.split_at(at);
    Some(Self::new(
      Ident::new(name),
      reference.trim_start_matches('@'),
    ))
  }
}

impl fmt::Display for Locator<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "{}@{}", self.ident.as_str(), self.reference.as_str())
  }
}

/// Borrowed view of an entry's `resolution` field.
///
/// Separates strict [`Self::locator`] validation from lenient effective
/// [`Self::protocol_hint`] classification so a malformed ident paired with a
/// `patch:` reference never silently becomes `None`.
#[derive(Clone, Copy)]
pub struct ResolutionView<'s> {
  raw: &'s str,
  cached: ResProto,
}

impl PartialEq for ResolutionView<'_> {
  #[inline]
  fn eq(&self, other: &Self) -> bool {
    self.raw == other.raw
  }
}

impl Eq for ResolutionView<'_> {}

impl Hash for ResolutionView<'_> {
  #[inline]
  fn hash<H: Hasher>(&self, state: &mut H) {
    self.raw.hash(state);
  }
}

impl<'s> ResolutionView<'s> {
  /// Wrap a raw unquoted resolution string with no cached protocol tag.
  #[inline]
  #[must_use]
  pub const fn new(raw: &'s str) -> Self {
    Self {
      raw,
      cached: ResProto::Unset,
    }
  }

  /// Wrap a resolution string with a protocol tag already known from compact derivation.
  #[inline]
  #[must_use]
  pub(crate) const fn with_cached_protocol(raw: &'s str, cached: ResProto) -> Self {
    Self { raw, cached }
  }

  /// Return the raw unquoted resolution string.
  #[inline]
  #[must_use]
  pub const fn raw(self) -> &'s str {
    self.raw
  }

  /// Strictly parse this resolution into a [`Locator`].
  #[inline]
  pub fn locator(self) -> Result<Locator<'s>, SyntaxError> {
    Locator::parse(self.raw)
  }

  /// Fast unchecked split of this already-parsed lockfile resolution into a
  /// [`Locator`] without re-validating every byte of the package ident.
  ///
  /// Use this when walking entries in hot paths (such as dependency resolution
  /// or protocol classification); prefer [`Self::locator`] when strict Yarn
  /// syntax validation is required.
  #[inline]
  #[must_use]
  pub fn locator_unchecked(self) -> Option<Locator<'s>> {
    Locator::from_resolution(self.raw)
  }

  /// Extract the reference portion of this resolution (without re-validating
  /// every byte of the package ident) and unwrap all leading `virtual:` layers
  /// (up to [`MAX_VIRTUAL_DEPTH`]).
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::EmptyInput`], [`SyntaxErrorKind::MissingSeparator`],
  /// or [`SyntaxErrorKind::EmptyReference`] if no reference follows `@`, or
  /// [`SyntaxErrorKind::InvalidVirtual`] / [`SyntaxErrorKind::VirtualDepthExceeded`]
  /// if a `virtual:` wrapper is malformed or exceeds [`MAX_VIRTUAL_DEPTH`].
  #[inline]
  pub fn effective_reference(self) -> Result<Reference<'s>, SyntaxError> {
    if self.raw.is_empty() {
      return Err(SyntaxError::new(SyntaxErrorKind::EmptyInput, 0));
    }
    let b = self.raw.as_bytes();
    let at = if b[0] == b'@' {
      memchr::memchr(b'/', b)
        .and_then(|sl| memchr::memchr(b'@', &b[sl + 1..]).map(|i| sl + 1 + i))
        .or_else(|| memchr::memchr(b'@', &b[1..]).map(|i| i + 1))
    } else {
      memchr::memchr(b'@', b)
    }
    .ok_or_else(|| SyntaxError::new(SyntaxErrorKind::MissingSeparator, self.raw.len()))?;
    let rest = self.raw[at + 1..].trim_start_matches('@');
    if rest.is_empty() {
      return Err(SyntaxError::new(SyntaxErrorKind::EmptyReference, at + 1));
    }
    Reference::new(rest).effective()
  }

  /// Return the validated [`WorkspacePath`] if this resolution's effective
  /// reference (after unwrapping any `virtual:` layers) is a directory-path
  /// `workspace:` reference.
  ///
  /// Returns `None` for non-workspace resolutions, semver `workspace:` ranges,
  /// or malformed `virtual:` wrappers.
  #[inline]
  #[must_use]
  pub fn workspace_path(self) -> Option<WorkspacePath<'s>> {
    if self.cached == ResProto::Npm {
      return None;
    }
    self.effective_reference().ok()?.workspace_path()
  }

  /// Return the effective [`ProtocolHint`] for this resolution, unwrapping
  /// `virtual:` layers even when the package ident is malformed.
  ///
  /// Malformed or overly deep `virtual:` wrappers are reported explicitly as
  /// [`ProtocolHint::MalformedVirtual`] or [`ProtocolHint::VirtualDepthExceeded`]
  /// rather than overloading [`Protocol::Virtual`].
  ///
  /// For compact derived `workspace:` and `npm:` resolutions this returns the
  /// cached protocol without rescanning the string.
  #[inline]
  #[must_use]
  pub fn protocol_hint(self) -> Option<ProtocolHint> {
    match self.cached {
      ResProto::Workspace => Some(ProtocolHint::Protocol(Protocol::Workspace)),
      ResProto::Npm => Some(ProtocolHint::Protocol(Protocol::Npm)),
      ResProto::Unset => {
        let reference = lenient_reference(self.raw)?;
        Some(match Reference::new(reference).effective() {
          Ok(eff) => ProtocolHint::Protocol(eff.protocol()),
          Err(err) if err.kind() == SyntaxErrorKind::VirtualDepthExceeded => {
            ProtocolHint::VirtualDepthExceeded
          }
          Err(_) => ProtocolHint::MalformedVirtual,
        })
      }
    }
  }
}

impl fmt::Display for ResolutionView<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.raw)
  }
}

impl fmt::Debug for ResolutionView<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Debug::fmt(self.raw, f)
  }
}

impl AsRef<str> for ResolutionView<'_> {
  fn as_ref(&self) -> &str {
    self.raw
  }
}

impl PartialEq<&str> for ResolutionView<'_> {
  fn eq(&self, other: &&str) -> bool {
    self.raw == *other
  }
}

impl PartialEq<str> for ResolutionView<'_> {
  fn eq(&self, other: &str) -> bool {
    self.raw == other
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn views_are_small_and_debug_is_readable() {
    assert_eq!(std::mem::size_of::<Ident<'_>>(), 16);
    assert_eq!(std::mem::size_of::<Descriptor<'_>>(), 24);
    assert_eq!(
      format!("{:?}", Range::from_raw("npm:^1")),
      "Range { raw: \"npm:^1\", protocol_sep_index: Some(3) }"
    );
    assert_eq!(
      format!("{:?}", Range::from_raw("*")),
      "Range { raw: \"*\", protocol_sep_index: None }"
    );
    assert_eq!(
      format!("{:?}", Ident::new("@s/a")),
      "Ident { scope: Some(\"@s\"), name: \"a\" }"
    );
    let r = Range::from_raw(":lead");
    assert_eq!((r.protocol_str(), r.selector()), (Some(""), "lead"));
    assert_eq!(r.protocol(), Protocol::Other);
  }

  #[test]
  fn ident_accessors_order_and_display() {
    let a = Ident::new("@b/a");
    assert_eq!((a.scope(), a.name(), a.as_str()), (Some("@b"), "a", "@b/a"));
    assert_eq!(a.to_string(), "@b/a");
    let mut v = [
      Ident::new("@a/z"),
      Ident::new("z"),
      Ident::new("@a/b"),
      Ident::new("a"),
    ];
    v.sort();
    let s: Vec<_> = v.iter().map(Ident::as_str).collect();
    assert_eq!(
      s,
      ["a", "z", "@a/b", "@a/z"],
      "unscoped first, then by scope and name"
    );
    assert_eq!(Ident::new("x"), Ident::new("x"));
    assert_ne!(Ident::new("@x/y"), Ident::new("y"));
  }

  #[test]
  fn strict_ident_descriptor_and_locator_parsing() {
    assert!(Ident::parse("@scope/pkg").is_ok());
    assert!(Ident::parse("lodash").is_ok());
    for bad in [
      "", "@", "@scope", "@scope/", "@/pkg", "a/b", "a b", "a@b", "a:b",
    ] {
      assert!(Ident::parse(bad).is_err(), "{bad:?}");
    }

    let loc = Locator::parse("@babel/core@npm:7.24.0").unwrap();
    assert_eq!(loc.ident().as_str(), "@babel/core");
    assert_eq!(loc.reference().protocol(), Protocol::Npm);
    assert_eq!(loc.reference().selector(), "7.24.0");

    assert_eq!(
      Locator::parse("a@@npm:1").unwrap_err().kind(),
      SyntaxErrorKind::ExtraSeparator
    );
    assert_eq!(
      Locator::parse("a@").unwrap_err().kind(),
      SyntaxErrorKind::EmptyReference
    );
    assert_eq!(
      Locator::parse("no-at").unwrap_err().kind(),
      SyntaxErrorKind::MissingSeparator
    );
    assert_eq!(
      Descriptor::parse("lodash@npm:^4.17.21").unwrap().raw(),
      Some("lodash@npm:^4.17.21")
    );
  }

  #[test]
  fn virtual_layers_and_effective_reference() {
    let r = Reference::new("virtual:abc123#virtual:def456#patch:pkg@npm%3A1.0.0#./a.patch");
    assert_eq!(r.protocol(), Protocol::Virtual);
    let v1 = r.virtual_layer().unwrap().unwrap();
    assert_eq!(v1.id, "abc123");
    assert_eq!(v1.virtual_id().unwrap().as_str(), "abc123");
    let v2 = v1.inner.virtual_layer().unwrap().unwrap();
    assert_eq!(v2.id, "def456");
    let eff = r.effective().unwrap();
    assert_eq!(eff.protocol(), Protocol::Patch);
    assert!(eff.patch().unwrap().is_some());

    for bad in ["virtual:nohash", "virtual:#npm:1", "virtual:id#"] {
      assert_eq!(
        Reference::new(bad).virtual_layer().unwrap_err().kind(),
        SyntaxErrorKind::InvalidVirtual,
        "{bad:?}"
      );
    }
  }

  #[test]
  fn workspace_selector_and_npm_alias_and_embedded_url_link() {
    let ws_range = Reference::new("workspace:^");
    assert_eq!(
      ws_range.workspace_selector(),
      Some(WorkspaceSelector::Range("^"))
    );
    assert_eq!(Range::from_raw("workspace:^").workspace_path(), None);

    let ws_path = Reference::new("workspace:packages/app");
    assert_eq!(
      ws_path.workspace_selector(),
      Some(WorkspaceSelector::Path(
        crate::graph::WorkspacePath::new("packages/app").unwrap()
      ))
    );

    let alias_desc = Descriptor::parse("my-alias@npm:@scope/target@^2.0.0").unwrap();
    assert_eq!(alias_desc.ident().as_str(), "my-alias");
    let alias = alias_desc.reference().npm_alias().unwrap().unwrap();
    assert_eq!(alias.target.as_str(), "@scope/target");
    assert_eq!(alias.range.as_str(), "^2.0.0");
    assert_eq!(Reference::new("npm:^1.2.3").npm_alias().unwrap(), None);

    // Never treat an embedded `@link:` inside a URL as a link protocol.
    let url_res = ResolutionView::new("pkg@https://example.com/@link:foo/bar.tgz");
    assert_eq!(
      url_res.protocol_hint(),
      Some(ProtocolHint::Protocol(Protocol::Other))
    );
    assert_eq!(
      url_res.locator().unwrap().reference().protocol(),
      Protocol::Other
    );
  }

  #[test]
  fn resolution_view_preserves_patch_hint_for_malformed_ident() {
    let bad = ResolutionView::new("bad ident@patch:foo@npm%3A1.0.0#./fix.patch");
    assert!(bad.locator().is_err());
    assert_eq!(
      bad.protocol_hint(),
      Some(ProtocolHint::Protocol(Protocol::Patch))
    );

    let bad_virt = ResolutionView::new("@broken@virtual:abc#patch:foo@npm%3A1.0.0#./fix.patch");
    assert!(bad_virt.locator().is_err());
    assert_eq!(
      bad_virt.protocol_hint(),
      Some(ProtocolHint::Protocol(Protocol::Patch))
    );

    let extra_at = ResolutionView::new("pkg@@patch:foo@npm%3A1.0.0#./fix.patch");
    assert_eq!(
      extra_at.locator().unwrap_err().kind(),
      SyntaxErrorKind::ExtraSeparator
    );
    assert_eq!(
      extra_at.protocol_hint(),
      Some(ProtocolHint::Protocol(Protocol::Patch))
    );

    let no_at = ResolutionView::new("plain-without-at");
    assert!(no_at.locator().is_err());
    assert_eq!(no_at.protocol_hint(), None);
  }

  #[test]
  fn lazy_patch_grammar_covers_encoding_params_flags_and_nesting() {
    // Strip ::params before splitting source#selector; decode %XX before splitting selector on &;
    // decode '+' only in ::params; retain duplicates, flags, raw hash text, ordered specs.
    let raw = "patch:is-odd@npm%3A3.0.1#optional!./a+1.patch%26./b.patch::version=3.0.1&hash=abc%2B123&flag&k=a+b&k=c";
    let patch = Reference::new(raw).patch().unwrap().unwrap();
    assert_eq!(patch.source(), "is-odd@npm:3.0.1");
    // '+' in selector is NOT decoded as space; '%26' IS decoded to '&' before splitting specs.
    assert_eq!(patch.selector(), "optional!./a+1.patch&./b.patch");
    assert_eq!(patch.raw_hash(), Some("abc%2B123"));

    let specs: Vec<_> = patch.specs().collect();
    assert_eq!(specs.len(), 2);
    assert!(specs[0].optional);
    assert_eq!(specs[0].target, "./a+1.patch");
    assert!(!specs[1].optional);
    assert_eq!(specs[1].target, "./b.patch");

    let params: Vec<_> = patch.params().map(Result::unwrap).collect();
    assert_eq!(params.len(), 5);
    assert_eq!(
      (
        params[0].key().as_str(),
        params[0].value().map(BindingValue::as_str)
      ),
      ("version", Some("3.0.1"))
    );
    assert_eq!(
      (
        params[1].key().as_str(),
        params[1].value().map(BindingValue::as_str)
      ),
      ("hash", Some("abc+123"))
    );
    assert_eq!(
      (
        params[2].key().as_str(),
        params[2].value().map(BindingValue::as_str)
      ),
      ("flag", None)
    );
    assert_eq!(
      (
        params[3].key().as_str(),
        params[3].value().map(BindingValue::as_str)
      ),
      ("k", Some("a b"))
    );
    assert_eq!(
      (
        params[4].key().as_str(),
        params[4].value().map(BindingValue::as_str)
      ),
      ("k", Some("c"))
    );

    // Invalid percent encoding is rejected strictly.
    assert_eq!(
      Patch::parse("patch:a@npm%3G1#./x.patch")
        .unwrap_err()
        .kind(),
      SyntaxErrorKind::InvalidPercentEncoding
    );
    assert_eq!(
      Patch::parse("patch:a@npm%3#./x.patch").unwrap_err().kind(),
      SyntaxErrorKind::InvalidPercentEncoding
    );

    // Nested patch sources unwrap inside-out.
    let nested =
      "patch:pkg@patch%3Apkg%40npm%253A1.0.0%23.%2Finner.patch#./outer.patch::version=1.0.0";
    let outer = Patch::parse(nested).unwrap();
    let chain = outer.unwrap_sources().unwrap();
    assert_eq!(chain.base, "pkg@npm:1.0.0");
    assert_eq!(chain.base_locator().unwrap().ident().as_str(), "pkg");
    assert_eq!(chain.layers.len(), 2);
    assert_eq!(chain.layers[0].selector, "./inner.patch");
    assert_eq!(chain.layers[1].selector, "./outer.patch");

    // Depth limit is enforced.
    let mut deep = "pkg@npm:1.0.0".to_owned();
    for _ in 0..=MAX_PATCH_DEPTH {
      let encoded = deep
        .replace('%', "%25")
        .replace('#', "%23")
        .replace(':', "%3A")
        .replace('@', "%40");
      deep = format!("pkg@patch:{encoded}#./p.patch");
    }
    let deep_patch = Locator::parse(&deep)
      .unwrap()
      .reference()
      .patch()
      .unwrap()
      .unwrap();
    assert_eq!(
      deep_patch.unwrap_sources().unwrap_err().kind(),
      SyntaxErrorKind::PatchDepthExceeded
    );
  }
}
