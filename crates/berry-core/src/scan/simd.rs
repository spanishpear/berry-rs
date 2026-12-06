//! Structural byte search and 64-byte `:` / `\n` bitmask windows for the scanner.
//!
//! [`PairWindow`] classifies 64 bytes at a time into `:` and `\n` bitmasks and
//! stays live across entry headers, inline scalar properties, and indented
//! `name: value` blocks so multiple lines and entries share each vector load.

use memchr::memchr;

/// Find `needle` in `b`, handling `<= 32`-byte slices inline with 8-byte SWAR
/// plus a short scalar tail so short lockfile tokens never pay indirect-call
/// dispatch into `memchr`.
#[inline]
pub(super) fn find(needle: u8, b: &[u8]) -> Option<usize> {
  const ONES: u64 = u64::from_ne_bytes([1; 8]);
  const HIGH: u64 = ONES << 7;
  let broadcast = ONES * u64::from(needle);
  let mut s = 0;
  while s < 32
    && let Some(word) = b.get(s..).and_then(<[u8]>::first_chunk)
  {
    let x = u64::from_le_bytes(*word) ^ broadcast;
    let zero = x.wrapping_sub(ONES) & !x & HIGH;
    if zero != 0 {
      return Some(s + (zero.trailing_zeros() / 8) as usize);
    }
    s += 8;
  }
  if b.len() <= 32 {
    while s < b.len() {
      if b[s] == needle {
        return Some(s);
      }
      s += 1;
    }
    return None;
  }
  memchr(needle, b.get(s..)?).map(|i| s + i)
}

/// Return the offset of the `\n` ending the line at `p`, or `b.len()` at EOF.
#[inline]
pub(super) fn line_end(b: &[u8], p: usize) -> usize {
  b.get(p..)
    .and_then(|rest| find(b'\n', rest))
    .map_or(b.len(), |i| p + i)
}

/// 64-byte structural bitmask classifier for `:` and `\n`.
pub(super) trait Mask64: Copy {
  /// Return `(colon_mask, newline_mask)` where bit `i` is `1` iff `block[i]`
  /// equals `b':'` or `b'\n'` respectively.
  fn mask64(block: &[u8; 64]) -> (u64, u64);
}

/// Portable bytewise classifier used on non-SIMD targets and equivalence tests.
#[cfg(any(
  test,
  not(any(
    all(target_arch = "x86_64", target_feature = "sse2"),
    all(target_arch = "aarch64", target_feature = "neon")
  ))
))]
#[derive(Clone, Copy)]
pub(super) struct PortableMask;

#[cfg(any(
  test,
  not(any(
    all(target_arch = "x86_64", target_feature = "sse2"),
    all(target_arch = "aarch64", target_feature = "neon")
  ))
))]
impl Mask64 for PortableMask {
  #[inline]
  fn mask64(block: &[u8; 64]) -> (u64, u64) {
    let mut colons = 0u64;
    let mut newlines = 0u64;
    for (i, &byte) in block.iter().enumerate() {
      colons |= u64::from(byte == b':') << i;
      newlines |= u64::from(byte == b'\n') << i;
    }
    (colons, newlines)
  }
}

/// Baseline x86-64 SSE2 64-byte classifier.
///
/// Uses 128-bit XMM operations rather than 256-bit AVX2 so multi-core Xeon
/// scans avoid `vzeroupper` transition stalls and AVX turbo license drops.
#[cfg(all(target_arch = "x86_64", target_feature = "sse2"))]
#[derive(Clone, Copy)]
pub(super) struct Sse2Mask;

#[cfg(all(target_arch = "x86_64", target_feature = "sse2"))]
impl Mask64 for Sse2Mask {
  #[inline]
  fn mask64(block: &[u8; 64]) -> (u64, u64) {
    use core::arch::x86_64::{__m128i, _mm_cmpeq_epi8, _mm_movemask_epi8, _mm_set1_epi8};
    // SAFETY: `[u8; 64]` and `[__m128i; 4]` have identical 64-byte bit layouts,
    // and `target_feature = "sse2"` is enabled by the enclosing `#[cfg]`.
    unsafe {
      let [v0, v1, v2, v3]: [__m128i; 4] = core::mem::transmute(*block);
      let colon = _mm_set1_epi8(b':'.cast_signed());
      let nl = _mm_set1_epi8(b'\n'.cast_signed());
      let c0 = u64::from(_mm_movemask_epi8(_mm_cmpeq_epi8(v0, colon)).cast_unsigned());
      let c1 = u64::from(_mm_movemask_epi8(_mm_cmpeq_epi8(v1, colon)).cast_unsigned());
      let c2 = u64::from(_mm_movemask_epi8(_mm_cmpeq_epi8(v2, colon)).cast_unsigned());
      let c3 = u64::from(_mm_movemask_epi8(_mm_cmpeq_epi8(v3, colon)).cast_unsigned());
      let n0 = u64::from(_mm_movemask_epi8(_mm_cmpeq_epi8(v0, nl)).cast_unsigned());
      let n1 = u64::from(_mm_movemask_epi8(_mm_cmpeq_epi8(v1, nl)).cast_unsigned());
      let n2 = u64::from(_mm_movemask_epi8(_mm_cmpeq_epi8(v2, nl)).cast_unsigned());
      let n3 = u64::from(_mm_movemask_epi8(_mm_cmpeq_epi8(v3, nl)).cast_unsigned());
      (
        c0 | (c1 << 16) | (c2 << 32) | (c3 << 48),
        n0 | (n1 << 16) | (n2 << 32) | (n3 << 48),
      )
    }
  }
}

/// Baseline `AArch64` NEON 64-byte classifier.
#[cfg(all(target_arch = "aarch64", target_feature = "neon"))]
#[derive(Clone, Copy)]
pub(super) struct NeonMask;

#[cfg(all(target_arch = "aarch64", target_feature = "neon"))]
impl Mask64 for NeonMask {
  #[inline]
  fn mask64(block: &[u8; 64]) -> (u64, u64) {
    use core::arch::aarch64::{
      uint8x16_t, vandq_u8, vceqq_u8, vdupq_n_u8, vgetq_lane_u64, vld1q_u8, vreinterpretq_u64_u8,
    };
    const WEIGHTS: [u8; 16] = [1, 2, 4, 8, 16, 32, 64, 128, 1, 2, 4, 8, 16, 32, 64, 128];

    #[inline]
    fn pack16(cmp: uint8x16_t, weights: uint8x16_t) -> u64 {
      // SAFETY: `target_feature = "neon"` is enabled by the enclosing `#[cfg]`.
      unsafe {
        let masked = vandq_u8(cmp, weights);
        let pair = vreinterpretq_u64_u8(masked);
        let lo = vgetq_lane_u64::<0>(pair).wrapping_mul(0x0101_0101_0101_0101) >> 56;
        let hi = vgetq_lane_u64::<1>(pair).wrapping_mul(0x0101_0101_0101_0101) >> 56;
        lo | (hi << 8)
      }
    }

    let ptr = block.as_ptr();
    // SAFETY: `target_feature = "neon"` is enabled and `block` has 64 initialized bytes.
    unsafe {
      let weights = vld1q_u8(WEIGHTS.as_ptr());
      let colon = vdupq_n_u8(b':');
      let nl = vdupq_n_u8(b'\n');
      let v0 = vld1q_u8(ptr);
      let v1 = vld1q_u8(ptr.add(16));
      let v2 = vld1q_u8(ptr.add(32));
      let v3 = vld1q_u8(ptr.add(48));
      let colons = pack16(vceqq_u8(v0, colon), weights)
        | (pack16(vceqq_u8(v1, colon), weights) << 16)
        | (pack16(vceqq_u8(v2, colon), weights) << 32)
        | (pack16(vceqq_u8(v3, colon), weights) << 48);
      let newlines = pack16(vceqq_u8(v0, nl), weights)
        | (pack16(vceqq_u8(v1, nl), weights) << 16)
        | (pack16(vceqq_u8(v2, nl), weights) << 32)
        | (pack16(vceqq_u8(v3, nl), weights) << 48);
      (colons, newlines)
    }
  }
}

#[cfg(all(target_arch = "x86_64", target_feature = "sse2"))]
pub(super) type DefaultMask = Sse2Mask;
#[cfg(all(target_arch = "aarch64", target_feature = "neon"))]
pub(super) type DefaultMask = NeonMask;
#[cfg(not(any(
  all(target_arch = "x86_64", target_feature = "sse2"),
  all(target_arch = "aarch64", target_feature = "neon")
)))]
pub(super) type DefaultMask = PortableMask;

/// Sliding 64-byte structural bitmask cache for `:` and `\n`.
#[derive(Clone, Copy)]
pub(super) struct PairWindow<M: Mask64> {
  base: usize,
  colons: u64,
  newlines: u64,
  _mask: core::marker::PhantomData<M>,
}

impl<M: Mask64> PairWindow<M> {
  /// Create an unpopulated window.
  #[inline]
  pub(super) const fn new() -> Self {
    Self {
      base: usize::MAX,
      colons: 0,
      newlines: 0,
      _mask: core::marker::PhantomData,
    }
  }

  /// Load a 64-byte window anchored at `at`, if at least 64 bytes remain.
  #[inline]
  fn load(&mut self, b: &[u8], at: usize) -> bool {
    let Some(block) = b
      .get(at..at.saturating_add(64))
      .and_then(<[u8]>::first_chunk::<64>)
    else {
      return false;
    };
    (self.colons, self.newlines) = M::mask64(block);
    self.base = at;
    true
  }

  /// Read the cached 64-bit mask corresponding to `NEEDLE` (`:` or `\n`).
  #[inline]
  const fn bits<const NEEDLE: u8>(&self) -> u64 {
    if NEEDLE == b':' {
      self.colons
    } else {
      self.newlines
    }
  }

  /// Find the next occurrence of `NEEDLE` (`:` or `\n`) at or after `s`.
  #[inline]
  fn next_matching<const NEEDLE: u8>(&mut self, b: &[u8], s: usize) -> Option<usize> {
    if s >= self.base && s - self.base < 64 {
      let masked = self.bits::<NEEDLE>() >> (s - self.base);
      if masked != 0 {
        return Some(s + masked.trailing_zeros() as usize);
      }
      return self.next_matching_miss::<NEEDLE>(b, self.base + 64);
    }
    self.next_matching_miss::<NEEDLE>(b, s)
  }

  /// Refill 64-byte windows from `next` onward until `NEEDLE` is found or `< 64` tail bytes remain.
  #[inline]
  fn next_matching_miss<const NEEDLE: u8>(&mut self, b: &[u8], mut next: usize) -> Option<usize> {
    while self.load(b, next) {
      let bits = self.bits::<NEEDLE>();
      if bits != 0 {
        return Some(next + bits.trailing_zeros() as usize);
      }
      next += 64;
    }
    find(NEEDLE, b.get(next..)?).map(|i| next + i)
  }

  /// Return the offset of the next `:` at or after `s` (`== s + memchr(b':', &b[s..])?`).
  #[inline]
  pub(super) fn next_colon(&mut self, b: &[u8], s: usize) -> Option<usize> {
    self.next_matching::<b':'>(b, s)
  }

  /// Return the offset of the next `\n` at or after `s` (`== s + memchr(b'\n', &b[s..])?`).
  #[inline]
  pub(super) fn next_newline(&mut self, b: &[u8], s: usize) -> Option<usize> {
    self.next_matching::<b'\n'>(b, s)
  }

  /// Return the offset of the next `\n` at or after `v`, or `b.len()` at EOF.
  #[inline]
  pub(super) fn line_end(&mut self, b: &[u8], v: usize) -> usize {
    self.next_newline(b, v).unwrap_or(b.len())
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  fn check_window_equivalence<M: Mask64>(b: &[u8]) {
    let mut win = PairWindow::<M>::new();
    let mut p = 0;
    while p <= b.len() {
      let expected_colon = b
        .get(p..)
        .and_then(|rest| memchr(b':', rest))
        .map(|i| p + i);
      assert_eq!(win.next_colon(b, p), expected_colon, "colon at {p}");
      let expected_nl = b
        .get(p..)
        .and_then(|rest| memchr(b'\n', rest))
        .map(|i| p + i);
      assert_eq!(win.next_newline(b, p), expected_nl, "next_newline at {p}");
      assert_eq!(
        win.line_end(b, p),
        expected_nl.unwrap_or(b.len()),
        "line_end at {p}"
      );
      p += 7;
    }
  }

  #[test]
  fn find_matches_memchr_across_boundaries() {
    for len in 0..96 {
      for at in 0..len {
        for byte in [b'\n', b':', 0, 0x8a, b'a'] {
          let mut buf = vec![b'x'; len];
          buf[at] = byte;
          if at + 3 < len {
            buf[at + 3] = b'\n';
          }
          for needle in *b"\n:" {
            assert_eq!(
              find(needle, &buf),
              memchr(needle, &buf),
              "{len} {at} {byte}"
            );
          }
        }
      }
    }
  }

  #[test]
  fn pair_window_matches_memchr_across_long_and_short_lines() {
    let mut sample = Vec::new();
    sample.extend_from_slice(b"    short: \"npm:1.0.0\"\n");
    sample.extend_from_slice(b"    \"@very-long-organization-scope/extremely-long-package-name-exceeding-sixty-four-bytes\": \"npm:^12.34.56-alpha.789\"\r\n");
    sample.extend_from_slice(b"    \"escaped\\\"quote:inside\": \"patch:pkg@npm%3A1.0.0#~/.yarn/patches/very-long-patch-path-exceeding-128-bytes-aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa.patch\"\n");
    sample.extend_from_slice(b"    eof-no-newline: 1.0.0");

    for cut in 0..=sample.len() {
      let slice = &sample[..cut];
      check_window_equivalence::<PortableMask>(slice);
      check_window_equivalence::<DefaultMask>(slice);
    }
  }
}
