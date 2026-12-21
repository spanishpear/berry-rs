//! Typed Yarn reference, virtual wrapper, workspace selector, and npm alias views.

use crate::derive::is_workspace_path;
use crate::graph::{VirtualId, WorkspacePath};
use crate::ident::{
  Bindings, DecodedLocator, Ident, Patch, PatchDescriptor, PathReference, Protocol, SyntaxError,
  SyntaxErrorKind,
};
use std::fmt;

/// Maximum nesting depth for chained `virtual:` reference wrappers.
pub const MAX_VIRTUAL_DEPTH: usize = 32;

/// A Yarn package reference or descriptor range (e.g. `npm:^1.0.0`,
/// `workspace:packages/app`, `virtual:abc#npm:1.0.0`, `patch:...`).
///
/// Wraps a borrowed `&'s str` without allocation and exposes structured
/// protocol classification, virtual unwrapping, workspace selector typing,
/// npm alias decomposition, and lazy patch parsing.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Reference<'s> {
  raw: &'s str,
}

/// One `virtual:<id>#<inner>` wrapper layer on a [`Reference`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Virtual<'s> {
  /// Virtual instance hash / identifier before `#`.
  pub id: &'s str,
  /// Wrapped inner reference after `#`.
  pub inner: Reference<'s>,
}

impl<'s> Virtual<'s> {
  /// Return the virtual id as a validated [`VirtualId`], if valid.
  #[inline]
  #[must_use]
  pub fn virtual_id(&self) -> Option<VirtualId<'s>> {
    VirtualId::new(self.id)
  }
}

/// Typed `workspace:` selector distinguishing a relative workspace directory
/// path from a semver range (`^`, `~`, `*`, `^1.2.3`, etc.).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum WorkspaceSelector<'s> {
  /// A relative path to a workspace directory (e.g. `.`, `packages/app`).
  Path(WorkspacePath<'s>),
  /// A workspace version range selector (e.g. `^`, `~`, `*`, `^1.0.0`).
  Range(&'s str),
}

/// Target package identity and range of an npm alias reference
/// (e.g. `npm:@scope/target@^1.2.3` or `npm:target@1.2.3`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct NpmAlias<'s> {
  /// Target package name being aliased.
  pub target: Ident<'s>,
  /// Target version or range after `@`.
  pub range: Reference<'s>,
}

impl<'s> Reference<'s> {
  /// Wrap a raw reference or range string.
  #[inline]
  #[must_use]
  pub const fn new(raw: &'s str) -> Self {
    Self { raw }
  }

  /// Return the underlying raw reference string.
  #[inline]
  #[must_use]
  pub const fn as_str(self) -> &'s str {
    self.raw
  }

  /// Byte index of the protocol separator `:`, if `self` begins with a valid
  /// Yarn protocol scheme (`[A-Za-z0-9+.-]+:`).
  #[inline]
  #[must_use]
  pub(crate) fn protocol_sep(self) -> Option<usize> {
    let b = self.raw.as_bytes();
    let colon = memchr::memchr(b':', b)?;
    // Empty or invalid scheme bytes before ':' (e.g. whitespace, '/', '@', '#')
    // are not valid protocol prefixes.
    if colon == 0 {
      return Some(0);
    }
    let valid_scheme = b[..colon]
      .iter()
      .all(|&c| c.is_ascii_alphanumeric() || matches!(c, b'+' | b'-' | b'.'));
    valid_scheme.then_some(colon)
  }

  /// Protocol prefix before `:`, if present.
  #[inline]
  #[must_use]
  pub fn protocol_str(self) -> Option<&'s str> {
    self.protocol_sep().map(|i| &self.raw[..i])
  }

  /// Selector after `<protocol>:`, or the full string when no protocol prefix is present.
  #[inline]
  #[must_use]
  pub fn selector(self) -> &'s str {
    self.protocol_sep().map_or(self.raw, |i| &self.raw[i + 1..])
  }

  /// Classify the leading protocol without scanning past the scheme separator.
  ///
  /// Embedded `@link:` or `workspace:` substrings inside URLs or selectors are
  /// never misclassified.
  #[inline]
  #[must_use]
  pub fn protocol(self) -> Protocol {
    match self.protocol_str() {
      None => Protocol::Implicit,
      Some("npm") => Protocol::Npm,
      Some("workspace") => Protocol::Workspace,
      Some("virtual") => Protocol::Virtual,
      Some("patch") => Protocol::Patch,
      Some("link") => Protocol::Link,
      Some("portal") => Protocol::Portal,
      Some("file") => Protocol::File,
      Some("exec") => Protocol::Exec,
      Some("git") => Protocol::Git,
      Some(p) if p.starts_with("git+") => Protocol::Git,
      Some(_) => Protocol::Other,
    }
  }

  /// Peel one `virtual:<id>#<inner>` layer if this reference uses `Protocol::Virtual`.
  ///
  /// Returns `Ok(None)` for non-virtual references and `Err(SyntaxError)` when
  /// a `virtual:` reference is missing `#`, has an empty id, or has an empty inner reference.
  #[inline]
  pub fn virtual_layer(self) -> Result<Option<Virtual<'s>>, SyntaxError> {
    let Some(sel) = self.raw.strip_prefix("virtual:") else {
      return Ok(None);
    };
    let prefix_len = "virtual:".len();
    let Some(hash) = memchr::memchr(b'#', sel.as_bytes()) else {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidVirtual,
        prefix_len,
      ));
    };
    let id = &sel[..hash];
    let inner = &sel[hash + 1..];
    if id.is_empty() || inner.is_empty() {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidVirtual,
        prefix_len + hash,
      ));
    }
    Ok(Some(Virtual {
      id,
      inner: Self::new(inner),
    }))
  }

  /// Unwrap all leading `virtual:<id>#` layers (up to [`MAX_VIRTUAL_DEPTH`])
  /// and return the effective underlying reference.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidVirtual`] if a `virtual:` layer is
  /// malformed, or [`SyntaxErrorKind::VirtualDepthExceeded`] if more than
  /// [`MAX_VIRTUAL_DEPTH`] layers are chained.
  #[inline]
  pub fn effective(self) -> Result<Self, SyntaxError> {
    let mut cur = self;
    for _ in 0..MAX_VIRTUAL_DEPTH {
      match cur.virtual_layer()? {
        Some(layer) => cur = layer.inner,
        None => return Ok(cur),
      }
    }
    if cur.raw.starts_with("virtual:") {
      Err(SyntaxError::new(SyntaxErrorKind::VirtualDepthExceeded, 0))
    } else {
      Ok(cur)
    }
  }

  /// Return the `::` [`Bindings`] suffix attached to this reference, if present.
  #[inline]
  #[must_use]
  pub fn bindings(self) -> Option<Bindings<'s>> {
    self
      .raw
      .split_once("::")
      .map(|(_, params)| Bindings::new(params))
  }

  /// Return this reference with any trailing `::` bindings stripped.
  #[inline]
  #[must_use]
  pub fn without_bindings(self) -> Self {
    match self.raw.split_once("::") {
      Some((head, _)) => Self::new(head),
      None => self,
    }
  }

  /// Extract and strictly validate a single `locator=` binding from `::` params,
  /// if this reference carries `::` bindings.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if any binding has invalid percent-encoding, if
  /// `locator` is bare or duplicated, or if the decoded locator is invalid.
  #[inline]
  pub fn locator_binding(self) -> Result<Option<DecodedLocator<'s>>, SyntaxError> {
    self.bindings().map_or(Ok(None), Bindings::locator)
  }

  /// Parse a `link:<path>[::<bindings>]` reference.
  ///
  /// Returns `Ok(None)` when `self` does not use the `link:` protocol.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidBinding`] if the target path before `::` is empty
  /// or contains a NUL byte.
  #[inline]
  pub fn link(self) -> Result<Option<PathReference<'s>>, SyntaxError> {
    let Some(sel) = self.raw.strip_prefix("link:") else {
      return Ok(None);
    };
    PathReference::parse_selector(sel, "link:".len()).map(Some)
  }

  /// Parse a `portal:<path>[::<bindings>]` reference.
  ///
  /// Returns `Ok(None)` when `self` does not use the `portal:` protocol.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidBinding`] if the target path before `::` is empty
  /// or contains a NUL byte.
  #[inline]
  pub fn portal(self) -> Result<Option<PathReference<'s>>, SyntaxError> {
    let Some(sel) = self.raw.strip_prefix("portal:") else {
      return Ok(None);
    };
    PathReference::parse_selector(sel, "portal:".len()).map(Some)
  }

  /// Parse a `file:<path>[::<bindings>]` reference.
  ///
  /// Returns `Ok(None)` when `self` does not use the `file:` protocol.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidBinding`] if the target path before `::` is empty
  /// or contains a NUL byte.
  #[inline]
  pub fn file(self) -> Result<Option<PathReference<'s>>, SyntaxError> {
    let Some(sel) = self.raw.strip_prefix("file:") else {
      return Ok(None);
    };
    PathReference::parse_selector(sel, "file:".len()).map(Some)
  }

  /// Classify a `workspace:` reference as either a [`WorkspacePath`] or a
  /// version range (`^`, `~`, `*`, semver range).
  ///
  /// Returns `None` for non-workspace references. Never treats `workspace:^`
  /// or other semver ranges as a directory path.
  #[inline]
  #[must_use]
  pub fn workspace_selector(self) -> Option<WorkspaceSelector<'s>> {
    let sel = self.raw.strip_prefix("workspace:")?;
    if is_workspace_path(sel)
      && let Ok(path) = WorkspacePath::new(sel)
    {
      Some(WorkspaceSelector::Path(path))
    } else {
      Some(WorkspaceSelector::Range(sel))
    }
  }

  /// If this is a directory-path `workspace:` reference (never `workspace:^` or
  /// another semver range), return the validated [`WorkspacePath`].
  #[inline]
  #[must_use]
  pub fn workspace_path(self) -> Option<WorkspacePath<'s>> {
    match self.workspace_selector()? {
      WorkspaceSelector::Path(path) => Some(path),
      WorkspaceSelector::Range(_) => None,
    }
  }

  /// Compare two references/ranges for equality after normalizing an implicit
  /// `"npm:"` prefix (e.g. `"^1.2.3"` equals `"npm:^1.2.3"`, while
  /// `"workspace:^"` does not equal `"^"`).
  #[inline]
  #[must_use]
  pub fn normalized_eq(self, other: Reference<'_>) -> bool {
    if self.raw == other.raw {
      return true;
    }
    normalize_npm_range(self) == normalize_npm_range(other)
  }

  /// Return `true` if `self` equals `range` after normalizing an implicit
  /// `"npm:"` prefix.
  #[inline]
  #[must_use]
  pub fn matches_range(self, range: &str) -> bool {
    self.normalized_eq(Reference::new(range))
  }

  /// Parse an `npm:` alias selector (`npm:<target>@<range>`, e.g.
  /// `npm:@scope/pkg@^1.0.0` or `npm:pkg@1.2.3`).
  ///
  /// Returns `Ok(None)` for non-`npm:` references and for ordinary non-aliased
  /// `npm:` version/range selectors (such as `npm:^1.2.3`).
  #[inline]
  pub fn npm_alias(self) -> Result<Option<NpmAlias<'s>>, SyntaxError> {
    let Some(sel) = self.raw.strip_prefix("npm:") else {
      return Ok(None);
    };
    let prefix_len = "npm:".len();
    let b = sel.as_bytes();
    let at = if b.first() == Some(&b'@') {
      let Some(slash) = memchr::memchr(b'/', b) else {
        return Err(SyntaxError::new(SyntaxErrorKind::InvalidAlias, prefix_len));
      };
      let Some(rel_at) = memchr::memchr(b'@', &b[slash + 1..]) else {
        return Err(SyntaxError::new(
          SyntaxErrorKind::InvalidAlias,
          prefix_len + slash,
        ));
      };
      slash + 1 + rel_at
    } else if let Some(at) = memchr::memchr(b'@', b) {
      at
    } else {
      return Ok(None);
    };
    let (target_raw, rest) = sel.split_at(at);
    let target = Ident::parse(target_raw)
      .map_err(|_| SyntaxError::new(SyntaxErrorKind::InvalidAlias, prefix_len))?;
    let target_range = &rest[1..];
    if target_range.is_empty() || target_range.starts_with('@') {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidAlias,
        prefix_len + at + 1,
      ));
    }
    Ok(Some(NpmAlias {
      target,
      range: Self::new(target_range),
    }))
  }

  /// Lazily parse a `patch:` reference without allocating.
  ///
  /// Returns `Ok(None)` when `self` does not begin with `patch:`. For
  /// virtual-wrapped patches (`virtual:id#patch:...`), call
  /// `self.effective()?.patch()`.
  #[inline]
  pub fn patch(self) -> Result<Option<Patch<'s>>, SyntaxError> {
    if !self.raw.starts_with("patch:") {
      return Ok(None);
    }
    Patch::parse(self.raw).map(Some)
  }

  /// Lazily parse a `patch:` descriptor (including nested unhashed
  /// `patch:patch:...` prefixes) without allocating.
  ///
  /// Returns `Ok(None)` when `self` does not begin with `patch:`.
  #[inline]
  pub fn patch_descriptor(self) -> Result<Option<PatchDescriptor<'s>>, SyntaxError> {
    if !self.raw.starts_with("patch:") {
      return Ok(None);
    }
    PatchDescriptor::parse(self.raw).map(Some)
  }
}

impl fmt::Display for Reference<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.raw)
  }
}

impl fmt::Debug for Reference<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_tuple("Reference").field(&self.raw).finish()
  }
}

impl AsRef<str> for Reference<'_> {
  fn as_ref(&self) -> &str {
    self.raw
  }
}

/// Normalize a range/reference for implicit `"npm:"` comparison.
///
/// Returns `(selector, is_npm_or_implicit)` so `"npm:^1.2.3"` and `"^1.2.3"`
/// both map to `("^1.2.3", true)`, whereas `"workspace:^"` maps to
/// `("workspace:^", false)` and `"npm:workspace:^"` maps to `("workspace:^", true)`.
#[inline]
fn normalize_npm_range(r: Reference<'_>) -> (&str, bool) {
  r.raw.strip_prefix("npm:").map_or_else(
    || (r.raw, r.protocol() == Protocol::Implicit),
    |sel| (sel, true),
  )
}
