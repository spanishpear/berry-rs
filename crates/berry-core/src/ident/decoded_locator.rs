//! Validated `Cow<'s, str>` Yarn locator newtype with cached `@` offset.

use crate::graph::WorkspacePath;
use crate::ident::{
  Ident, Locator, Reference, SyntaxError, WorkspaceSelector, split_ident_and_ref_strict,
};
use std::borrow::Cow;
use std::fmt;
use std::hash::{Hash, Hasher};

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
