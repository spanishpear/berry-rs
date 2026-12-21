//! Typed `::` reference bindings ([`Bindings`], [`BindingParam`], [`BindingKey`],
//! [`BindingValue`]).
//!
//! Yarn attaches query-style `::key=value&...` bindings to `link:`, `portal:`,
//! `file:`, and `patch:` references (for example
//! `link:./packages/foo::locator=%40scope%2Froot%40workspace%3A.`).
//!
//! [`Bindings`] is a zero-allocation `Copy` view over the raw text after `::`.
//! [`Bindings::locator`] strictly validates every parameter, rejects bare
//! `locator` flags and duplicate `locator=` bindings, and returns a
//! pre-validated [`DecodedLocator`].

use crate::ident::decoded_locator::DecodedLocator;
use crate::ident::percent::percent_decode_with_offset;
use crate::ident::{SyntaxError, SyntaxErrorKind};
use std::borrow::Cow;
use std::fmt;

/// Query-decoded key of a `::` [`BindingParam`] (`+` decoded as space, `%XX`
/// strictly decoded as UTF-8).
#[derive(Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct BindingKey<'s>(Cow<'s, str>);

impl BindingKey<'_> {
  /// Return the decoded key text.
  #[inline]
  #[must_use]
  pub fn as_str(&self) -> &str {
    self.0.as_ref()
  }

  /// Convert into an owned `'static` [`BindingKey`].
  #[inline]
  #[must_use]
  pub fn into_owned(self) -> BindingKey<'static> {
    BindingKey(Cow::Owned(self.0.into_owned()))
  }
}

impl fmt::Display for BindingKey<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.0.as_ref())
  }
}

impl fmt::Debug for BindingKey<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_tuple("BindingKey").field(&self.0).finish()
  }
}

impl AsRef<str> for BindingKey<'_> {
  #[inline]
  fn as_ref(&self) -> &str {
    self.0.as_ref()
  }
}

impl PartialEq<str> for BindingKey<'_> {
  #[inline]
  fn eq(&self, other: &str) -> bool {
    self.0.as_ref() == other
  }
}

impl PartialEq<&str> for BindingKey<'_> {
  #[inline]
  fn eq(&self, other: &&str) -> bool {
    self.0.as_ref() == *other
  }
}

/// Query-decoded value of a `::` [`BindingParam`] (`+` decoded as space, `%XX`
/// strictly decoded as UTF-8).
#[derive(Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct BindingValue<'s>(Cow<'s, str>);

impl<'s> BindingValue<'s> {
  /// Return the decoded value text.
  #[inline]
  #[must_use]
  pub fn as_str(&self) -> &str {
    self.0.as_ref()
  }

  /// Consume this wrapper and return the inner `Cow<'s, str>`.
  #[inline]
  #[must_use]
  pub fn into_cow(self) -> Cow<'s, str> {
    self.0
  }

  /// Convert into an owned `'static` [`BindingValue`].
  #[inline]
  #[must_use]
  pub fn into_owned(self) -> BindingValue<'static> {
    BindingValue(Cow::Owned(self.0.into_owned()))
  }
}

impl fmt::Display for BindingValue<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.0.as_ref())
  }
}

impl fmt::Debug for BindingValue<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_tuple("BindingValue").field(&self.0).finish()
  }
}

impl AsRef<str> for BindingValue<'_> {
  #[inline]
  fn as_ref(&self) -> &str {
    self.0.as_ref()
  }
}

impl PartialEq<str> for BindingValue<'_> {
  #[inline]
  fn eq(&self, other: &str) -> bool {
    self.0.as_ref() == other
  }
}

impl PartialEq<&str> for BindingValue<'_> {
  #[inline]
  fn eq(&self, other: &&str) -> bool {
    self.0.as_ref() == *other
  }
}

/// One ordered `::` binding parameter or bare flag.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct BindingParam<'s> {
  key: BindingKey<'s>,
  value: Option<BindingValue<'s>>,
  raw: &'s str,
}

impl<'s> BindingParam<'s> {
  /// Query-decoded parameter key (`+` decoded as space, `%XX` strictly decoded).
  #[inline]
  #[must_use]
  pub const fn key(&self) -> &BindingKey<'s> {
    &self.key
  }

  /// Query-decoded parameter value, or `None` for a bare flag without `=`.
  #[inline]
  #[must_use]
  pub const fn value(&self) -> Option<&BindingValue<'s>> {
    self.value.as_ref()
  }

  /// Exact raw `&`-delimited parameter text from the original input.
  #[inline]
  #[must_use]
  pub const fn raw(&self) -> &'s str {
    self.raw
  }

  /// Decompose into `(key, value, raw)` without cloning.
  #[inline]
  #[must_use]
  pub fn into_parts(self) -> (BindingKey<'s>, Option<BindingValue<'s>>, &'s str) {
    (self.key, self.value, self.raw)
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
    self.params_with_offsets().map(|res| res.map(|(_, p)| p))
  }

  #[inline]
  fn params_with_offsets(
    self,
  ) -> impl Iterator<Item = Result<(usize, BindingParam<'s>), SyntaxError>> {
    let items = (!self.raw.is_empty()).then_some(self.raw);
    items
      .into_iter()
      .flat_map(|p| p.split('&'))
      .scan(0usize, |offset, raw| {
        let start = *offset;
        *offset += raw.len() + 1;
        Some((start, raw))
      })
      .map(|(start, raw)| parse_binding_param(raw, start).map(|param| (start, param)))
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
  /// parses the decoded locator strictly via [`DecodedLocator::parse`].
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidPercentEncoding`] on malformed `%XX`
  /// escapes, [`SyntaxErrorKind::InvalidBinding`] on bare or duplicate
  /// `locator` parameters, or any [`SyntaxError`] from [`DecodedLocator::parse`].
  pub fn locator(self) -> Result<Option<DecodedLocator<'s>>, SyntaxError> {
    let mut found: Option<DecodedLocator<'s>> = None;
    for item in self.params_with_offsets() {
      let (offset, param) = item?;
      let (key, value, _) = param.into_parts();
      if key != "locator" {
        continue;
      }
      if found.is_some() {
        return Err(SyntaxError::new(SyntaxErrorKind::InvalidBinding, offset));
      }
      let Some(val) = value else {
        return Err(SyntaxError::new(SyntaxErrorKind::InvalidBinding, offset));
      };
      found = Some(DecodedLocator::parse(val.into_cow())?);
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

/// Parse one `&`-delimited query parameter or bare flag from `::params`,
/// reporting error byte offsets relative to the full `Bindings` string.
#[inline]
fn parse_binding_param(raw: &str, base_offset: usize) -> Result<BindingParam<'_>, SyntaxError> {
  if let Some((raw_key, raw_val)) = raw.split_once('=') {
    let key = BindingKey(percent_decode_with_offset(raw_key, true, base_offset)?);
    let value = BindingValue(percent_decode_with_offset(
      raw_val,
      true,
      base_offset + raw_key.len() + 1,
    )?);
    Ok(BindingParam {
      key,
      value: Some(value),
      raw,
    })
  } else {
    let key = BindingKey(percent_decode_with_offset(raw, true, base_offset)?);
    Ok(BindingParam {
      key,
      value: None,
      raw,
    })
  }
}
