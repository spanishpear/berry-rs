//! Strict `%XX` percent-decoding and zero-allocation streaming validation.
//!
//! Both [`percent_decode`] (RFC 3986 path/component semantics; `+` is literal)
//! and [`percent_decode_query`] (query/binding semantics; `+` decodes to `' '`)
//! return `Cow::Borrowed` without allocating when no escape bytes are present,
//! reject truncated or non-hex `%` sequences, and reject decoded byte sequences
//! that are not valid UTF-8.

use crate::ident::{SyntaxError, SyntaxErrorKind};
use std::borrow::Cow;

/// Decode a single ASCII hex nibble.
#[inline]
const fn hex_val(b: u8) -> Option<u8> {
  match b {
    b'0'..=b'9' => Some(b - b'0'),
    b'a'..=b'f' => Some(b - b'a' + 10),
    b'A'..=b'F' => Some(b - b'A' + 10),
    _ => None,
  }
}

/// Decode two ASCII hex nibbles into one byte.
#[inline]
pub const fn decode_hex_pair(hi: u8, lo: u8) -> Option<u8> {
  let (Some(h), Some(l)) = (hex_val(hi), hex_val(lo)) else {
    return None;
  };
  Some((h << 4) | l)
}

/// Strictly percent-decode `input` (`%XX` only; `+` is preserved literally).
///
/// Returns `Cow::Borrowed(input)` without allocating when `input` contains no
/// `%` byte.
///
/// # Errors
///
/// Returns [`SyntaxErrorKind::InvalidPercentEncoding`] with the offending byte
/// offset if `input` contains an incomplete/non-hex `%XX` escape or if the
/// decoded bytes are not valid UTF-8.
#[inline]
pub fn percent_decode(input: &str) -> Result<Cow<'_, str>, SyntaxError> {
  percent_decode_with_offset(input, false, 0)
}

/// Strictly percent-decode a query component (`%XX` escapes and `+` as space).
///
/// Returns `Cow::Borrowed(input)` without allocating when `input` contains
/// neither `%` nor `+`.
///
/// # Errors
///
/// Returns [`SyntaxErrorKind::InvalidPercentEncoding`] with the offending byte
/// offset if `input` contains an incomplete/non-hex `%XX` escape or if the
/// decoded bytes are not valid UTF-8.
#[inline]
pub fn percent_decode_query(input: &str) -> Result<Cow<'_, str>, SyntaxError> {
  percent_decode_with_offset(input, true, 0)
}

/// Strictly percent-decode `input`, reporting errors relative to `base_offset`.
pub fn percent_decode_with_offset(
  input: &str,
  plus_as_space: bool,
  base_offset: usize,
) -> Result<Cow<'_, str>, SyntaxError> {
  let bytes = input.as_bytes();
  let first_escape = if plus_as_space {
    memchr::memchr2(b'%', b'+', bytes)
  } else {
    memchr::memchr(b'%', bytes)
  };
  let Some(first) = first_escape else {
    return Ok(Cow::Borrowed(input));
  };

  let mut out = Vec::with_capacity(bytes.len());
  out.extend_from_slice(&bytes[..first]);
  let mut i = first;
  while i < bytes.len() {
    match bytes[i] {
      b'%' => {
        if i + 2 >= bytes.len() {
          return Err(earliest_decode_error(&out, bytes, i, base_offset));
        }
        let Some(decoded) = decode_hex_pair(bytes[i + 1], bytes[i + 2]) else {
          return Err(earliest_decode_error(&out, bytes, i, base_offset));
        };
        out.push(decoded);
        i += 3;
      }
      b'+' if plus_as_space => {
        out.push(b' ');
        i += 1;
      }
      b => {
        out.push(b);
        i += 1;
      }
    }
  }

  String::from_utf8(out).map(Cow::Owned).map_err(|err| {
    let bad_decoded_idx = err.utf8_error().valid_up_to();
    let raw_off = raw_offset_for_decoded_index(bytes, bad_decoded_idx);
    SyntaxError::new(
      SyntaxErrorKind::InvalidPercentEncoding,
      base_offset + raw_off,
    )
  })
}

/// Zero-allocation streaming validator for strict `%XX` + UTF-8 encoding.
///
/// Validates that every `%` introduces two ASCII hex digits and that the
/// resulting decoded byte stream is valid UTF-8 (RFC 3629), without allocating.
#[inline]
pub fn validate_percent_encoding(input: &str, base_offset: usize) -> Result<(), SyntaxError> {
  let bytes = input.as_bytes();
  let Some(mut i) = memchr::memchr(b'%', bytes) else {
    // Input is already a valid `&str` with no `%` escapes.
    return Ok(());
  };

  while i < bytes.len() {
    let start = i;
    let b0 = next_decoded_byte(bytes, &mut i, base_offset)?;
    if b0 < 0x80 {
      continue;
    }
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
    for slot in &mut seq[1..width] {
      if i >= bytes.len() {
        return Err(SyntaxError::new(
          SyntaxErrorKind::InvalidPercentEncoding,
          base_offset + start,
        ));
      }
      let cont = next_decoded_byte(bytes, &mut i, base_offset)?;
      if (cont & 0xC0) != 0x80 {
        return Err(SyntaxError::new(
          SyntaxErrorKind::InvalidPercentEncoding,
          base_offset + start,
        ));
      }
      *slot = cont;
    }
    if std::str::from_utf8(&seq[..width]).is_err() {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidPercentEncoding,
        base_offset + start,
      ));
    }
  }
  Ok(())
}

/// Read one decoded byte from `bytes` at `*idx`, advancing `*idx`.
#[inline]
fn next_decoded_byte(bytes: &[u8], idx: &mut usize, base_offset: usize) -> Result<u8, SyntaxError> {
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

/// Report the earliest error offset: if `out` already contains an invalid UTF-8
/// sequence before the malformed `%XX` at `escape_offset`, report that earlier
/// offset so `percent_decode_with_offset` and `validate_percent_encoding` agree.
#[cold]
fn earliest_decode_error(
  out: &[u8],
  bytes: &[u8],
  escape_offset: usize,
  base_offset: usize,
) -> SyntaxError {
  if let Err(utf8_err) = std::str::from_utf8(out) {
    let raw_off = raw_offset_for_decoded_index(bytes, utf8_err.valid_up_to());
    return SyntaxError::new(
      SyntaxErrorKind::InvalidPercentEncoding,
      base_offset + raw_off.min(escape_offset),
    );
  }
  SyntaxError::new(
    SyntaxErrorKind::InvalidPercentEncoding,
    base_offset + escape_offset,
  )
}

/// Map a decoded byte index back to its raw byte offset in `bytes`.
fn raw_offset_for_decoded_index(bytes: &[u8], decoded_idx: usize) -> usize {
  let mut raw = 0;
  let mut dec = 0;
  while raw < bytes.len() && dec < decoded_idx {
    raw += if bytes[raw] == b'%' && raw + 2 < bytes.len() {
      3
    } else {
      1
    };
    dec += 1;
  }
  raw
}
