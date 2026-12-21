//! Typed path-based Yarn references (`link:`, `portal:`, `file:`) split into
//! a validated [`ReferencePath`] and optional `::` [`Bindings`].

use crate::ident::bindings::{BindingParam, Bindings, parse_binding_param};
use crate::ident::decoded_locator::DecodedLocator;
use crate::ident::{SyntaxError, SyntaxErrorKind};
use std::fmt;

/// Validated target path of a `link:`, `portal:`, or `file:` reference.
///
/// Enforces that the path is non-empty, contains no NUL bytes (`\0`), and has
/// no unstripped `::` binding delimiter.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ReferencePath<'s>(&'s str);

impl<'s> ReferencePath<'s> {
  /// Validate a non-empty reference path containing neither NUL bytes nor `::`.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidBinding`] if `path` is empty, contains
  /// `\0`, or contains `::`.
  #[inline]
  pub fn new(path: &'s str) -> Result<Self, SyntaxError> {
    Self::new_with_offset(path, 0)
  }

  #[inline]
  fn new_with_offset(path: &'s str, base_offset: usize) -> Result<Self, SyntaxError> {
    if path.is_empty() {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidBinding,
        base_offset,
      ));
    }
    let nul = memchr::memchr(0, path.as_bytes());
    let colons = path.find("::");
    let bad = match (nul, colons) {
      (Some(a), Some(b)) => Some(a.min(b)),
      (a, b) => a.or(b),
    };
    if let Some(pos) = bad {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidBinding,
        base_offset + pos,
      ));
    }
    Ok(Self(path))
  }

  /// Return the underlying target path slice.
  #[inline]
  #[must_use]
  pub const fn as_str(self) -> &'s str {
    self.0
  }
}

impl fmt::Display for ReferencePath<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.0)
  }
}

impl AsRef<str> for ReferencePath<'_> {
  #[inline]
  fn as_ref(&self) -> &str {
    self.0
  }
}

impl PartialEq<str> for ReferencePath<'_> {
  #[inline]
  fn eq(&self, other: &str) -> bool {
    self.0 == other
  }
}

impl PartialEq<&str> for ReferencePath<'_> {
  #[inline]
  fn eq(&self, other: &&str) -> bool {
    self.0 == *other
  }
}

/// Typed view of a path-based Yarn reference (`link:`, `portal:`, or `file:`)
/// split into its validated [`ReferencePath`] and optional `::` [`Bindings`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PathReference<'s> {
  path: ReferencePath<'s>,
  bindings: Option<Bindings<'s>>,
}

impl<'s> PathReference<'s> {
  /// Parse the selector portion of a `link:`, `portal:`, or `file:` reference
  /// (after `<protocol>:`), rejecting empty paths and NUL bytes.
  #[inline]
  pub(super) fn parse_selector(selector: &'s str, base_offset: usize) -> Result<Self, SyntaxError> {
    let (raw_path, bindings) = match selector.split_once("::") {
      Some((path, params)) => (path, Some(Bindings::new(params))),
      None => (selector, None),
    };
    let path = ReferencePath::new_with_offset(raw_path, base_offset)?;
    Ok(Self { path, bindings })
  }

  /// Validated target path before any `::` bindings.
  #[inline]
  #[must_use]
  pub const fn path(self) -> ReferencePath<'s> {
    self.path
  }

  /// Optional `::` bindings attached to this reference.
  #[inline]
  #[must_use]
  pub const fn bindings(self) -> Option<Bindings<'s>> {
    self.bindings
  }

  /// Lazily iterate the ordered `::` binding parameters, if any.
  #[inline]
  pub fn params(self) -> impl Iterator<Item = Result<BindingParam<'s>, SyntaxError>> {
    self
      .bindings
      .filter(|b| !b.is_empty())
      .into_iter()
      .flat_map(|b| b.as_str().split('&'))
      .map(parse_binding_param)
  }

  /// Extract and strictly validate the single `locator=` binding, if present.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if any parameter has invalid percent-encoding, if
  /// `locator` is bare or duplicated, or if the decoded locator is invalid.
  #[inline]
  pub fn locator(self) -> Result<Option<DecodedLocator<'s>>, SyntaxError> {
    self.bindings.map_or(Ok(None), Bindings::locator)
  }
}
