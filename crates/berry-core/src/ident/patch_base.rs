//! Zero-allocation streaming Yarn `patch:` base decoder.
//!
//! Yarn encodes patch base locators inside `patch:<encoded-source>#<selector>`
//! with `%XX` escapes and may append archive bindings (`::...`, `%3A%3A...`,
//! `:%3A...`, or `%3A:...`). [`PatchBase`] validates percent-encoding and
//! UTF-8, rejects NUL bytes (`\0` / `%00`), and strips trailing archive
//! bindings without allocating.

use crate::ident::decoded_locator::DecodedLocator;
use crate::ident::patch::MAX_PATCH_DEPTH;
use crate::ident::percent::{decode_hex_pair, percent_decode_with_offset};
use crate::ident::{Locator, SyntaxError, SyntaxErrorKind};
use std::borrow::Cow;
use std::fmt;
use std::hash::{Hash, Hasher};

/// Validated, zero-allocation streaming view of a `patch:` base locator with
/// any trailing `::` / `%3A%3A` archive bindings stripped.
///
/// Equality and hashing compare the *decoded* UTF-8 bytes so
/// `pkg%40npm%3A1.0.0` and `pkg@npm:1.0.0` compare equal.
#[derive(Clone, Copy)]
pub struct PatchBase<'s> {
  raw_base: &'s str,
  raw_bindings: Option<&'s str>,
  decoded_len: usize,
  has_escapes: bool,
}

impl<'s> PatchBase<'s> {
  /// Validate and parse a raw (possibly percent-encoded) `patch:` base string
  /// without allocating.
  ///
  /// Rejects empty bases, invalid `%XX` escapes, invalid decoded UTF-8, and
  /// NUL bytes (`\0` or `%00`), and strips trailing `::` / `%3A%3A` archive
  /// bindings.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidPatch`] if the base is empty or
  /// contains a NUL byte, or [`SyntaxErrorKind::InvalidPercentEncoding`] on
  /// malformed `%XX` escapes or invalid decoded UTF-8.
  pub fn parse(raw: &'s str) -> Result<Self, SyntaxError> {
    Self::parse_with_offset(raw, 0)
  }

  /// Internal entry point reporting errors relative to `base_offset`.
  pub(crate) fn parse_with_offset(raw: &'s str, base_offset: usize) -> Result<Self, SyntaxError> {
    let bytes = raw.as_bytes();
    if bytes.is_empty() {
      return Err(SyntaxError::new(SyntaxErrorKind::InvalidPatch, base_offset));
    }

    let mut i = 0usize;
    let mut decoded_len = 0usize;
    let mut has_escapes = false;
    let mut prev_colon_start: Option<(usize, bool)> = None;
    let mut split: Option<(usize, usize, usize, bool)> = None;

    while i < bytes.len() {
      let start = i;
      let is_esc = bytes[i] == b'%';
      let b0 = read_decoded_byte(bytes, &mut i, base_offset)?;
      if b0 == 0 {
        return Err(SyntaxError::new(
          SyntaxErrorKind::InvalidPatch,
          base_offset + start,
        ));
      }

      if b0 < 0x80 {
        if split.is_none() {
          if b0 == b':' {
            if let Some((first_colon, esc_before_first)) = prev_colon_start {
              // Two consecutive decoded ':' bytes mark the start of archive bindings.
              // `decoded_len` currently includes the first ':', so subtract 1.
              split = Some((first_colon, i, decoded_len - 1, esc_before_first));
            } else {
              prev_colon_start = Some((start, has_escapes));
              decoded_len += 1;
              has_escapes |= is_esc;
            }
          } else {
            prev_colon_start = None;
            decoded_len += 1;
            has_escapes |= is_esc;
          }
        }
        continue;
      }

      // Multi-byte UTF-8 sequence validation on stack (zero heap allocation).
      let width = match b0 {
        0xC2..=0xDF => 2,
        0xE0..=0xEF => 3,
        0xF0..=0xF4 => 4,
        _ => {
          return Err(SyntaxError::new(
            SyntaxErrorKind::InvalidPercentEncoding,
            base_offset + start,
          ));
        }
      };
      let mut seq = [b0, 0, 0, 0];
      let mut seq_escaped = is_esc;
      for slot in &mut seq[1..width] {
        if i >= bytes.len() {
          return Err(SyntaxError::new(
            SyntaxErrorKind::InvalidPercentEncoding,
            base_offset + start,
          ));
        }
        seq_escaped |= bytes[i] == b'%';
        *slot = read_decoded_byte(bytes, &mut i, base_offset)?;
      }
      if std::str::from_utf8(&seq[..width]).is_err() {
        return Err(SyntaxError::new(
          SyntaxErrorKind::InvalidPercentEncoding,
          base_offset + start,
        ));
      }
      if split.is_none() {
        prev_colon_start = None;
        decoded_len += width;
        has_escapes |= seq_escaped;
      }
    }

    let (raw_base, raw_bindings, final_len, final_has_escapes) = match split {
      Some((base_end, bindings_start, len, esc)) => {
        (&raw[..base_end], Some(&raw[bindings_start..]), len, esc)
      }
      None => (raw, None, decoded_len, has_escapes),
    };

    if raw_base.is_empty() {
      return Err(SyntaxError::new(SyntaxErrorKind::InvalidPatch, base_offset));
    }

    Ok(Self {
      raw_base,
      raw_bindings,
      decoded_len: final_len,
      has_escapes: final_has_escapes,
    })
  }

  /// Raw (possibly still percent-encoded) base slice with archive bindings stripped.
  #[inline]
  #[must_use]
  pub const fn raw(self) -> &'s str {
    self.raw_base
  }

  /// Raw archive-binding suffix after `::` / `%3A%3A`, if present.
  #[inline]
  #[must_use]
  pub const fn raw_bindings(self) -> Option<&'s str> {
    self.raw_bindings
  }

  /// Exact UTF-8 byte length of the decoded base string.
  #[inline]
  #[must_use]
  pub const fn decoded_len(self) -> usize {
    self.decoded_len
  }

  /// Whether the raw base contains any `%XX` escapes.
  #[inline]
  #[must_use]
  pub const fn has_escapes(self) -> bool {
    self.has_escapes
  }

  /// Zero-allocation streaming iterator over the decoded UTF-8 bytes of the base.
  #[inline]
  #[must_use]
  pub fn bytes(self) -> PatchBaseBytes<'s> {
    PatchBaseBytes {
      raw: self.raw_base.as_bytes(),
      pos: 0,
      remaining: self.decoded_len,
    }
  }

  /// Compare the decoded base against `other` without allocating.
  #[inline]
  #[must_use]
  pub fn eq_str(self, other: &str) -> bool {
    if self.decoded_len != other.len() {
      return false;
    }
    if !self.has_escapes {
      return self.raw_base == other;
    }
    self.bytes().eq(other.bytes())
  }

  /// Check whether the decoded base starts with `prefix` without allocating.
  #[inline]
  #[must_use]
  pub fn starts_with(self, prefix: &str) -> bool {
    if prefix.len() > self.decoded_len {
      return false;
    }
    if !self.has_escapes {
      return self.raw_base.starts_with(prefix);
    }
    self.bytes().take(prefix.len()).eq(prefix.bytes())
  }

  /// Decode the base string, borrowing without allocation when no `%XX` escapes
  /// are present.
  #[inline]
  #[must_use]
  pub fn decode(self) -> Cow<'s, str> {
    if !self.has_escapes {
      return Cow::Borrowed(self.raw_base);
    }
    percent_decode_with_offset(self.raw_base, false, 0).unwrap_or(Cow::Borrowed(self.raw_base))
  }

  /// Decode and strictly parse this base as a [`DecodedLocator`].
  ///
  /// Avoids heap allocation when [`Self::has_escapes`] is `false`.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if the decoded base is not a valid `<ident>@<reference>`.
  #[inline]
  pub fn locator(self) -> Result<DecodedLocator<'s>, SyntaxError> {
    DecodedLocator::parse(self.decode())
  }

  /// Decode this base, unwrap any nested `patch:` and `virtual:` layers (up to
  /// [`MAX_PATCH_DEPTH`] / [`crate::ident::MAX_VIRTUAL_DEPTH`]), and strip any
  /// trailing `::` archive bindings to return the innermost effective
  /// [`DecodedLocator`].
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if any layer is not a valid locator, has malformed
  /// `virtual:` / `patch:` syntax, or exceeds nesting depth limits.
  #[inline]
  pub fn effective_locator(self) -> Result<DecodedLocator<'s>, SyntaxError> {
    self.effective_locator_with_limit(MAX_PATCH_DEPTH)
  }

  /// Internal helper bounding nested `patch:` unwrapping by `max_depth`.
  pub(crate) fn effective_locator_with_limit(
    self,
    max_depth: usize,
  ) -> Result<DecodedLocator<'s>, SyntaxError> {
    let mut current = self.decode();
    for depth in 0..=max_depth {
      let loc = Locator::parse(current.as_ref())?;
      let eff = loc.reference().effective()?;
      if let Some(inner_patch) = eff.patch()? {
        if depth == max_depth {
          return Err(SyntaxError::new(SyntaxErrorKind::PatchDepthExceeded, 0));
        }
        let next_base = inner_patch.base()?;
        current = Cow::Owned(next_base.decode().into_owned());
      } else {
        let stripped = eff.without_bindings();
        if stripped.as_str() == loc.reference_str() {
          return DecodedLocator::parse(current);
        }
        let rebuilt = format!("{}@{}", loc.ident().as_str(), stripped.as_str());
        return DecodedLocator::parse(Cow::Owned(rebuilt));
      }
    }
    Err(SyntaxError::new(SyntaxErrorKind::PatchDepthExceeded, 0))
  }
}

/// Zero-allocation streaming byte iterator over a validated [`PatchBase`].
#[derive(Clone, Debug)]
pub struct PatchBaseBytes<'s> {
  raw: &'s [u8],
  pos: usize,
  remaining: usize,
}

impl Iterator for PatchBaseBytes<'_> {
  type Item = u8;

  #[inline]
  fn next(&mut self) -> Option<u8> {
    if self.pos >= self.raw.len() {
      return None;
    }
    let b = self.raw[self.pos];
    if b == b'%' && self.pos + 2 < self.raw.len() {
      let decoded = decode_hex_pair(self.raw[self.pos + 1], self.raw[self.pos + 2])?;
      self.pos += 3;
      self.remaining -= 1;
      Some(decoded)
    } else {
      self.pos += 1;
      self.remaining -= 1;
      Some(b)
    }
  }

  #[inline]
  fn size_hint(&self) -> (usize, Option<usize>) {
    (self.remaining, Some(self.remaining))
  }
}

impl ExactSizeIterator for PatchBaseBytes<'_> {}

impl PartialEq for PatchBase<'_> {
  #[inline]
  fn eq(&self, other: &Self) -> bool {
    if self.decoded_len != other.decoded_len {
      return false;
    }
    if !self.has_escapes && !other.has_escapes {
      return self.raw_base == other.raw_base;
    }
    self.bytes().eq(other.bytes())
  }
}

impl Eq for PatchBase<'_> {}

impl Hash for PatchBase<'_> {
  fn hash<H: Hasher>(&self, state: &mut H) {
    self.decoded_len.hash(state);
    for b in self.bytes() {
      state.write_u8(b);
    }
  }
}

impl fmt::Display for PatchBase<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    if !self.has_escapes {
      return f.write_str(self.raw_base);
    }
    let mut iter = self.bytes();
    while let Some(b0) = iter.next() {
      if b0 < 0x80 {
        let buf = [b0];
        if let Ok(s) = std::str::from_utf8(&buf) {
          f.write_str(s)?;
        }
        continue;
      }
      let width = match b0 {
        0xC2..=0xDF => 2,
        0xE0..=0xEF => 3,
        _ => 4,
      };
      let mut buf = [b0, 0, 0, 0];
      for slot in &mut buf[1..width] {
        *slot = iter.next().unwrap_or(0);
      }
      if let Ok(s) = std::str::from_utf8(&buf[..width]) {
        f.write_str(s)?;
      }
    }
    Ok(())
  }
}

impl fmt::Debug for PatchBase<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("PatchBase")
      .field("raw_base", &self.raw_base)
      .field("raw_bindings", &self.raw_bindings)
      .field("decoded_len", &self.decoded_len)
      .finish()
  }
}

/// Read one decoded byte from `bytes` at `*idx`, advancing `*idx`.
#[inline]
fn read_decoded_byte(bytes: &[u8], idx: &mut usize, base_offset: usize) -> Result<u8, SyntaxError> {
  let i = *idx;
  if bytes[i] == b'%' {
    if i + 2 >= bytes.len() {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidPercentEncoding,
        base_offset + i,
      ));
    }
    let Some(decoded) = decode_hex_pair(bytes[i + 1], bytes[i + 2]) else {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidPercentEncoding,
        base_offset + i,
      ));
    };
    *idx = i + 3;
    Ok(decoded)
  } else {
    *idx = i + 1;
    Ok(bytes[i])
  }
}
