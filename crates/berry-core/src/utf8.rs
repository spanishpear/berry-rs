//! Parallel and chunk-fused UTF-8 validation of byte input.
//!
//! Splits occur exclusively right after `'\n'` (`0x0A`), which never appears
//! inside a multi-byte UTF-8 sequence. Every piece of a valid input therefore
//! begins and ends on a character boundary, and for an invalid input the
//! earliest piece offset `start + valid_up_to` equals
//! `std::str::from_utf8(input).unwrap_err().valid_up_to()`.
//!
//! Within each piece, [`first_invalid_in_chunk`] scans 64 bytes at a time with
//! SIMD ASCII high-bit checks (SSE2 on `x86_64`, NEON on `aarch64`) and
//! delegates non-ASCII lines and `< 64`-byte tails to `std::str::from_utf8`.

use crate::error::{Error, ErrorKind};
use crate::pipeline::auto_chunks;

/// Validate `b` as UTF-8 in as many pieces as the parse will use chunks.
pub fn validate(b: &[u8]) -> Result<&str, Error> {
  validate_in(b, b.len().div_ceil(auto_chunks()))
}

/// [`validate`] with pieces of about `piece` bytes (0: one piece).
pub fn validate_in(b: &[u8], piece: usize) -> Result<&str, Error> {
  let valid_up_to = if piece == 0 || b.len() <= piece {
    first_invalid_in_chunk(b)
  } else {
    first_invalid(b, 0, piece)
  };
  if let Some(at) = valid_up_to {
    return Err(invalid_utf8(at));
  }
  // SAFETY: `valid_up_to` is `None` only when `first_invalid_in_chunk`
  // accepted `b` directly or accepted every piece of a `'\n'`-aligned
  // partition of `b` (`first_invalid`), proving `b` is valid UTF-8.
  Ok(unsafe { std::str::from_utf8_unchecked(b) })
}

/// Construct an [`ErrorKind::InvalidUtf8`] parse error at byte offset `at`.
#[cold]
#[inline(never)]
pub fn invalid_utf8(at: usize) -> Error {
  Error::new(ErrorKind::InvalidUtf8, at)
}

/// Return the exact `std::str::from_utf8(b).unwrap_err().valid_up_to()` offset
/// within `b`, or `None` when `b` is valid UTF-8.
///
/// Fast-paths 64-byte ASCII blocks with SIMD high-bit checks while `b` is hot
/// in L1/L2 cache, falling back to `std::str::from_utf8` up to the next `'\n'`
/// whenever a non-ASCII byte is encountered.
#[inline]
pub fn first_invalid_in_chunk(b: &[u8]) -> Option<usize> {
  let mut offset = 0usize;
  while let Some(block) = b
    .get(offset..offset.saturating_add(64))
    .and_then(<[u8]>::first_chunk::<64>)
  {
    if is_ascii_64(block) {
      offset += 64;
      continue;
    }
    let next_nl = b
      .get(offset + 64..)
      .and_then(|rest| memchr::memchr(b'\n', rest))
      .map_or(b.len(), |pos| offset + 64 + pos + 1);
    if let Err(err) = std::str::from_utf8(&b[offset..next_nl]) {
      return Some(offset + err.valid_up_to());
    }
    offset = next_nl;
  }
  if offset < b.len()
    && let Err(err) = std::str::from_utf8(&b[offset..])
  {
    return Some(offset + err.valid_up_to());
  }
  None
}

/// Return `true` iff all 64 bytes in `block` have bit 7 unset (`< 0x80`).
#[inline]
fn is_ascii_64(block: &[u8; 64]) -> bool {
  #[cfg(all(target_arch = "x86_64", target_feature = "sse2"))]
  {
    use core::arch::x86_64::{__m128i, _mm_movemask_epi8, _mm_or_si128};
    // SAFETY: `[u8; 64]` and `[__m128i; 4]` are both 64 initialized bytes,
    // `transmute` copies by value without alignment assumptions on `block`,
    // and `target_feature = "sse2"` is verified at compile time.
    unsafe {
      let [v0, v1, v2, v3]: [__m128i; 4] = core::mem::transmute(*block);
      let any = _mm_or_si128(_mm_or_si128(v0, v1), _mm_or_si128(v2, v3));
      _mm_movemask_epi8(any) == 0
    }
  }
  #[cfg(all(target_arch = "aarch64", target_feature = "neon"))]
  {
    use core::arch::aarch64::{vld1q_u8, vmaxvq_u8, vorrq_u8};
    let ptr = block.as_ptr();
    // SAFETY: `block` has 64 initialized bytes, `vld1q_u8` accepts 1-byte
    // alignment, and `target_feature = "neon"` is verified at compile time.
    unsafe {
      let v0 = vld1q_u8(ptr);
      let v1 = vld1q_u8(ptr.add(16));
      let v2 = vld1q_u8(ptr.add(32));
      let v3 = vld1q_u8(ptr.add(48));
      let any = vorrq_u8(vorrq_u8(v0, v1), vorrq_u8(v2, v3));
      vmaxvq_u8(any) < 0x80
    }
  }
  #[cfg(not(any(
    all(target_arch = "x86_64", target_feature = "sse2"),
    all(target_arch = "aarch64", target_feature = "neon"),
  )))]
  {
    block.iter().all(u8::is_ascii)
  }
}

/// Offset (relative to the input start, `base` is the offset of `b`) of the
/// first byte that is not part of a valid UTF-8 prefix of the input, if any.
fn first_invalid(b: &[u8], base: usize, piece: usize) -> Option<usize> {
  if b.len() > piece
    && let Some(nl) = memchr::memchr(b'\n', b.get(b.len() / 2..).unwrap_or(&[]))
  {
    let cut = b.len() / 2 + nl + 1;
    if cut < b.len() {
      let (left, right) = b.split_at(cut);
      let (l, r) = rayon::join(
        || first_invalid(left, base, piece),
        || first_invalid(right, base + cut, piece),
      );
      return l.or(r);
    }
  }
  first_invalid_in_chunk(b).map(|rel| base + rel)
}

#[cfg(test)]
mod tests {
  use super::*;

  fn std_offset(b: &[u8]) -> Option<usize> {
    std::str::from_utf8(b).err().map(|e| e.valid_up_to())
  }

  fn check(b: &[u8]) {
    assert_eq!(first_invalid_in_chunk(b), std_offset(b), "{b:?} chunk");
    for piece in [0, 1, 2, 3, 5, 16, 64, 1 << 20] {
      let got = validate_in(b, piece).err().map(|e| e.offset());
      assert_eq!(got, std_offset(b), "{b:?} piece {piece}");
      if let Ok(s) = validate_in(b, piece) {
        assert_eq!(s.as_bytes(), b);
      }
    }
  }

  #[test]
  fn matches_std_on_small_inputs() {
    let cases: [&[u8]; 14] = [
      b"",
      b"\n",
      b"ascii only\nlines\n",
      "\u{e9}\n\u{3000}\n\u{1f600}\n".as_bytes(),
      b"\xff",
      b"\n\xff",
      b"a\n\xffb\n",
      b"a\n\xc3",                    // truncated 2-byte char at the end
      b"a\n\xc3\nb",                 // truncated char right before '\n'
      b"\xe3\x80\n\x80",             // truncated 3-byte char, then a continuation byte
      b"ok\nok\nok\n\xed\xa0\x80\n", // surrogate
      b"\xf4\x90\x80\x80\n",         // above U+10FFFF
      b"\xc0\xaf\n",                 // overlong
      b"x\n\n\n\n\xe2\x82",
    ];
    for b in cases {
      check(b);
    }
  }

  #[test]
  fn every_single_corruption_of_a_mixed_text_matches_std() {
    let text = format!(
      "{}a\u{e9}b\n{}\nline two \u{3000}\n\u{1f600}\n\nlast\u{e9}",
      "x".repeat(70),
      "y".repeat(65),
    )
    .repeat(2);
    check(text.as_bytes());
    for at in 0..text.len() {
      for bad in [0xff_u8, 0x80, 0xc3, 0xe3, b'\n'] {
        let mut b = text.clone().into_bytes();
        b[at] = bad;
        check(&b);
      }
    }
  }

  #[test]
  fn fused_parse_bytes_prioritizes_earliest_utf8_error_over_parse_errors() {
    use std::fmt::Write as _;
    const HEAD: &str = "# This file is generated by running \"yarn install\" inside your project.\n# Manual changes might be lost - proceed with caution!\n\n__metadata:\n  version: 8\n  cacheKey: 10\n\n";
    let mut base = HEAD.to_owned();
    base.push_str("bad@1:\n  bogus: 1\n\n");
    for i in 0..64 {
      let _ = write!(base, "pkg-{i}@npm:1:\n  version: 1.0.{i}\n\n");
    }
    base.push_str("not an entry tail\n");

    for pos in [
      5,
      HEAD.len() - 4,
      HEAD.len() + 3,
      base.len() / 2,
      base.len() - 3,
    ] {
      let mut bytes = base.clone().into_bytes();
      bytes[pos] = 0xff;
      let err = crate::parse_bytes(&bytes).unwrap_err();
      assert_eq!(err.kind(), ErrorKind::InvalidUtf8, "pos {pos}");
      assert_eq!(err.offset(), std_offset(&bytes).unwrap(), "pos {pos}");
    }
  }
}
