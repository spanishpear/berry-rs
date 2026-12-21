//! Typed `::` reference bindings, decoded locators, and `link:`/`portal:` views.
//!
//! Yarn attaches query-style `::key=value&...` bindings to `link:`, `portal:`,
//! `file:`, and `patch:` references (for example
//! `link:./packages/foo::locator=%40scope%2Froot%40workspace%3A.`).
//!
//! [`Bindings`] is a zero-allocation `Copy` view over the raw text after `::`.
//! [`Bindings::locator`] strictly validates every parameter, rejects bare
//! `locator` flags and duplicate `locator=` bindings, and returns a
//! pre-validated [`DecodedLocator`].

use crate::graph::WorkspacePath;
use crate::ident::percent::percent_decode_with_offset;
use crate::ident::{
  Ident, Locator, Reference, SyntaxError, SyntaxErrorKind, WorkspaceSelector,
  split_ident_and_ref_strict,
};
use std::borrow::Cow;
use std::fmt;
use std::hash::{Hash, Hasher};

/// One ordered `::` binding parameter or bare flag.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct BindingParam<'s> {
  /// Query-decoded parameter key (`+` decoded as space, `%XX` strictly decoded).
  pub key: Cow<'s, str>,
  /// Query-decoded parameter value, or `None` for a bare flag without `=`.
  pub value: Option<Cow<'s, str>>,
  /// Exact raw `&`-delimited parameter text from the original input.
  pub raw: &'s str,
}

/// A strictly validated Yarn locator (`<ident>@<reference>`) backed by
/// `Cow<'s, str>`, avoiding heap allocation when no percent-decoding was needed.
///
/// Stores the pre-validated `@` separator offset so [`Self::as_locator`],
/// [`Self::ident`], and [`Self::reference`] are `O(1)` without re-parsing.
#[derive(Clone)]
pub struct DecodedLocator<'s> {
  raw: Cow<'s, str>,
  at: usize,
}

impl<'s> DecodedLocator<'s> {
  /// Strictly parse and validate a possibly borrowed or owned locator string.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if `raw` is not a valid `<ident>@<reference>` locator.
  #[inline]
  pub fn parse(raw: Cow<'s, str>) -> Result<Self, SyntaxError> {
    let (_, _, at) = split_ident_and_ref_strict(raw.as_ref())?;
    Ok(Self { raw, at })
  }

  /// Borrow this decoded locator as a zero-copy [`Locator`].
  #[inline]
  #[must_use]
  pub fn as_locator(&self) -> Locator<'_> {
    let s = self.raw.as_ref();
    Locator::new(Ident::new(&s[..self.at]), &s[self.at + 1..])
  }

  /// Return the package [`Ident`] of this locator.
  #[inline]
  #[must_use]
  pub fn ident(&self) -> Ident<'_> {
    Ident::new(&self.raw.as_ref()[..self.at])
  }

  /// Return the typed [`Reference`] of this locator.
  #[inline]
  #[must_use]
  pub fn reference(&self) -> Reference<'_> {
    Reference::new(&self.raw.as_ref()[self.at + 1..])
  }

  /// Return the validated [`WorkspacePath`] if this locator's effective
  /// reference is a directory-path `workspace:` reference.
  #[inline]
  #[must_use]
  pub fn workspace_path(&self) -> Option<WorkspacePath<'_>> {
    let eff = self.reference().effective().ok()?;
    match eff.workspace_selector()? {
      WorkspaceSelector::Path(path) => Some(path),
      WorkspaceSelector::Range(_) => None,
    }
  }

  /// Return the underlying full locator text (`<ident>@<reference>`).
  #[inline]
  #[must_use]
  pub fn as_str(&self) -> &str {
    self.raw.as_ref()
  }

  /// Convert into an owned `'static` [`DecodedLocator`].
  #[inline]
  #[must_use]
  pub fn into_owned(self) -> DecodedLocator<'static> {
    DecodedLocator {
      raw: Cow::Owned(self.raw.into_owned()),
      at: self.at,
    }
  }
}

impl PartialEq for DecodedLocator<'_> {
  #[inline]
  fn eq(&self, other: &Self) -> bool {
    self.raw.as_ref() == other.raw.as_ref()
  }
}

impl Eq for DecodedLocator<'_> {}

impl Hash for DecodedLocator<'_> {
  #[inline]
  fn hash<H: Hasher>(&self, state: &mut H) {
    self.raw.as_ref().hash(state);
  }
}

impl fmt::Display for DecodedLocator<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.raw.as_ref())
  }
}

impl fmt::Debug for DecodedLocator<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_tuple("DecodedLocator").field(&self.raw).finish()
  }
}

impl AsRef<str> for DecodedLocator<'_> {
  #[inline]
  fn as_ref(&self) -> &str {
    self.raw.as_ref()
  }
}

/// Zero-allocation borrowed view of Yarn `::` binding parameters.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Bindings<'s> {
  raw: &'s str,
}

impl<'s> Bindings<'s> {
  /// Wrap a raw `::` parameter string (everything after `::`).
  #[inline]
  #[must_use]
  pub const fn new(raw: &'s str) -> Self {
    Self { raw }
  }

  /// Return the raw undecoded parameter string after `::`.
  #[inline]
  #[must_use]
  pub const fn as_str(self) -> &'s str {
    self.raw
  }

  /// Whether the parameter string is empty.
  #[inline]
  #[must_use]
  pub const fn is_empty(self) -> bool {
    self.raw.is_empty()
  }

  /// Lazily iterate the ordered `&`-delimited parameters and bare flags,
  /// decoding `+` as space and `%XX` strictly.
  #[inline]
  pub fn params(self) -> impl Iterator<Item = Result<BindingParam<'s>, SyntaxError>> {
    let items = (!self.raw.is_empty()).then_some(self.raw);
    items
      .into_iter()
      .flat_map(|p| p.split('&'))
      .map(parse_binding_param)
  }

  /// Return the raw undecoded value of the first non-empty `hash=...` parameter.
  #[inline]
  #[must_use]
  pub fn raw_hash(self) -> Option<&'s str> {
    self
      .raw
      .split('&')
      .find_map(|item| item.strip_prefix("hash=").filter(|h| !h.is_empty()))
  }

  /// Extract and strictly validate a single `locator=<encoded-locator>` binding.
  ///
  /// Validates percent-encoding on all parameters in `self`, rejects a bare
  /// `locator` flag without `=`, rejects duplicate `locator=` parameters, and
  /// parses the decoded locator strictly via [`Locator::parse`].
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidPercentEncoding`] on malformed `%XX`
  /// escapes, [`SyntaxErrorKind::InvalidBinding`] on bare or duplicate
  /// `locator` parameters, or any [`SyntaxError`] from [`Locator::parse`].
  pub fn locator(self) -> Result<Option<DecodedLocator<'s>>, SyntaxError> {
    let mut found: Option<DecodedLocator<'s>> = None;
    for param in self.params() {
      let param = param?;
      if param.key.as_ref() != "locator" {
        continue;
      }
      if found.is_some() {
        return Err(SyntaxError::new(SyntaxErrorKind::InvalidBinding, 0));
      }
      let Some(val) = param.value else {
        return Err(SyntaxError::new(SyntaxErrorKind::InvalidBinding, 0));
      };
      found = Some(DecodedLocator::parse(val)?);
    }
    Ok(found)
  }
}

impl fmt::Display for Bindings<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.raw)
  }
}

impl fmt::Debug for Bindings<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_tuple("Bindings").field(&self.raw).finish()
  }
}

impl AsRef<str> for Bindings<'_> {
  #[inline]
  fn as_ref(&self) -> &str {
    self.raw
  }
}

/// Typed view of a path-based Yarn reference (`link:` or `portal:`) split into
/// its target path and optional `::` [`Bindings`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PathReference<'s> {
  path: &'s str,
  bindings: Option<Bindings<'s>>,
}

impl<'s> PathReference<'s> {
  /// Parse the selector portion of a `link:` or `portal:` reference (after
  /// `<protocol>:`), rejecting empty paths.
  #[inline]
  pub(crate) fn parse_selector(selector: &'s str, base_offset: usize) -> Result<Self, SyntaxError> {
    let (path, bindings) = match selector.split_once("::") {
      Some((path, params)) => (path, Some(Bindings::new(params))),
      None => (selector, None),
    };
    if path.is_empty() {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidBinding,
        base_offset,
      ));
    }
    Ok(Self { path, bindings })
  }

  /// Target path before any `::` bindings.
  #[inline]
  #[must_use]
  pub const fn path(self) -> &'s str {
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

/// Parse one `&`-delimited query parameter or bare flag from `::params`.
#[inline]
fn parse_binding_param(raw: &str) -> Result<BindingParam<'_>, SyntaxError> {
  if let Some((raw_key, raw_val)) = raw.split_once('=') {
    let key = percent_decode_with_offset(raw_key, true, 0)?;
    let value = percent_decode_with_offset(raw_val, true, raw_key.len() + 1)?;
    Ok(BindingParam {
      key,
      value: Some(value),
      raw,
    })
  } else {
    let key = percent_decode_with_offset(raw, true, 0)?;
    Ok(BindingParam {
      key,
      value: None,
      raw,
    })
  }
}
