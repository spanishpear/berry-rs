//! 16-byte SIMD (baseline SSE2 on `x86_64`, NEON on `aarch64`) and scalar LUT
//! byte classification for single-pass Yarn package ident and locator scanning.
//!
//! A single signed `i8` comparison against `0x21` catches both ASCII control /
//! whitespace bytes (`0x00..=0x20`) and all non-ASCII bytes (`0x80..=0xFF`);
//! six equality checks cover the remaining forbidden/delimiter ASCII bytes
//! (`@`, `/`, `:`, `#`, `\`, `0x7F`).

/// Byte class for single-pass package ident scanning.
pub(super) const CLASS_VALID: u8 = 0;
pub(super) const CLASS_AT: u8 = 1;
pub(super) const CLASS_SLASH: u8 = 2;
pub(super) const CLASS_INVALID: u8 = 3;
pub(super) const CLASS_NON_ASCII: u8 = 4;

pub(super) const IDENT_BYTE_CLASS: [u8; 256] = {
  let mut table = [CLASS_VALID; 256];
  let mut i = 0usize;
  while i < 256 {
    table[i] = if i <= 0x20 || i == 0x7F {
      CLASS_INVALID
    } else if i >= 0x80 {
      CLASS_NON_ASCII
    } else if i == b'@' as usize {
      CLASS_AT
    } else if i == b'/' as usize {
      CLASS_SLASH
    } else if i == b':' as usize || i == b'#' as usize || i == b'\\' as usize {
      CLASS_INVALID
    } else {
      CLASS_VALID
    };
    i += 1;
  }
  table
};

/// Return a 16-bit mask (in the low 16 bits of `u32`) where bit `k` is `1` iff
/// `chunk[k]` is NOT [`CLASS_VALID`].
#[cfg(all(target_arch = "x86_64", target_feature = "sse2"))]
#[inline]
pub(super) fn non_valid_mask_16(chunk: &[u8; 16]) -> u32 {
  use core::arch::x86_64::{
    __m128i, _mm_cmpeq_epi8, _mm_cmpgt_epi8, _mm_loadu_si128, _mm_movemask_epi8, _mm_or_si128,
    _mm_set1_epi8,
  };
  // SAFETY: `target_feature = "sse2"` is enabled by the enclosing `#[cfg]`, and
  // `chunk: &[u8; 16]` guarantees `chunk.as_ptr()` points to 16 valid initialized
  // bytes for an unaligned 128-bit load (`_mm_loadu_si128` has no alignment
  // requirement).
  #[allow(clippy::cast_ptr_alignment)]
  unsafe {
    let v = _mm_loadu_si128(chunk.as_ptr().cast::<__m128i>());
    // In signed i8, `0x00..=0x20` are `0..=32` and `0x80..=0xFF` are `-128..=-1`,
    // so `0x21 > v` matches both ASCII control/space and all non-ASCII bytes.
    let m_low_or_non_ascii = _mm_cmpgt_epi8(_mm_set1_epi8(0x21), v);
    let m_at = _mm_cmpeq_epi8(v, _mm_set1_epi8(b'@'.cast_signed()));
    let m_sl = _mm_cmpeq_epi8(v, _mm_set1_epi8(b'/'.cast_signed()));
    let m_co = _mm_cmpeq_epi8(v, _mm_set1_epi8(b':'.cast_signed()));
    let m_ha = _mm_cmpeq_epi8(v, _mm_set1_epi8(b'#'.cast_signed()));
    let m_bs = _mm_cmpeq_epi8(v, _mm_set1_epi8(b'\\'.cast_signed()));
    let m_del = _mm_cmpeq_epi8(v, _mm_set1_epi8(0x7F));
    let bad = _mm_or_si128(
      _mm_or_si128(
        _mm_or_si128(m_low_or_non_ascii, m_at),
        _mm_or_si128(m_sl, m_co),
      ),
      _mm_or_si128(_mm_or_si128(m_ha, m_bs), m_del),
    );
    _mm_movemask_epi8(bad).cast_unsigned()
  }
}

/// Return a 16-bit mask (in the low 16 bits of `u32`) where bit `k` is `1` iff
/// `chunk[k]` is NOT [`CLASS_VALID`].
#[cfg(all(target_arch = "aarch64", target_feature = "neon"))]
#[inline]
pub(super) fn non_valid_mask_16(chunk: &[u8; 16]) -> u32 {
  use core::arch::aarch64::{
    uint8x16_t, vandq_u8, vceqq_u8, vcltq_s8, vdupq_n_s8, vdupq_n_u8, vgetq_lane_u64, vld1q_u8,
    vorrq_u8, vreinterpretq_s8_u8, vreinterpretq_u64_u8,
  };
  const WEIGHTS: [u8; 16] = [1, 2, 4, 8, 16, 32, 64, 128, 1, 2, 4, 8, 16, 32, 64, 128];

  // SAFETY: `target_feature = "neon"` is enabled by the enclosing `#[cfg]`, and
  // `chunk: &[u8; 16]` and `WEIGHTS: [u8; 16]` each guarantee 16 valid bytes.
  unsafe {
    let v: uint8x16_t = vld1q_u8(chunk.as_ptr());
    let m_low_or_non_ascii = vcltq_s8(vreinterpretq_s8_u8(v), vdupq_n_s8(0x21));
    let m_at = vceqq_u8(v, vdupq_n_u8(b'@'));
    let m_sl = vceqq_u8(v, vdupq_n_u8(b'/'));
    let m_co = vceqq_u8(v, vdupq_n_u8(b':'));
    let m_ha = vceqq_u8(v, vdupq_n_u8(b'#'));
    let m_bs = vceqq_u8(v, vdupq_n_u8(b'\\'));
    let m_del = vceqq_u8(v, vdupq_n_u8(0x7F));
    let bad = vorrq_u8(
      vorrq_u8(vorrq_u8(m_low_or_non_ascii, m_at), vorrq_u8(m_sl, m_co)),
      vorrq_u8(vorrq_u8(m_ha, m_bs), m_del),
    );
    let weights = vld1q_u8(WEIGHTS.as_ptr());
    let pair = vreinterpretq_u64_u8(vandq_u8(bad, weights));
    let lo = vgetq_lane_u64::<0>(pair).wrapping_mul(0x0101_0101_0101_0101) >> 56;
    let hi = vgetq_lane_u64::<1>(pair).wrapping_mul(0x0101_0101_0101_0101) >> 56;
    #[allow(clippy::cast_possible_truncation)]
    let mask = (lo | (hi << 8)) as u32;
    mask
  }
}

/// Portable scalar fallback for targets without baseline SSE2 or NEON.
#[cfg(not(any(
  all(target_arch = "x86_64", target_feature = "sse2"),
  all(target_arch = "aarch64", target_feature = "neon")
)))]
#[inline]
pub(super) fn non_valid_mask_16(chunk: &[u8; 16]) -> u32 {
  non_valid_mask_16_scalar(chunk)
}

/// Reference scalar 16-byte classifier used on non-SIMD targets and in
/// exhaustive SIMD equivalence tests.
#[cfg(any(
  test,
  not(any(
    all(target_arch = "x86_64", target_feature = "sse2"),
    all(target_arch = "aarch64", target_feature = "neon")
  ))
))]
#[inline]
fn non_valid_mask_16_scalar(chunk: &[u8; 16]) -> u32 {
  let mut mask = 0u32;
  let mut i = 0usize;
  while i < 16 {
    if IDENT_BYTE_CLASS[chunk[i] as usize] != CLASS_VALID {
      mask |= 1u32 << i;
    }
    i += 1;
  }
  mask
}

/// Advance `i` across contiguous [`CLASS_VALID`] bytes using 16-byte SIMD
/// chunks followed by a scalar tail.
#[inline]
pub(super) fn scan_valid_from(b: &[u8], mut i: usize) -> usize {
  while let Some(chunk) = b.get(i..).and_then(<[u8]>::first_chunk::<16>) {
    let mask = non_valid_mask_16(chunk);
    if mask != 0 {
      return i + mask.trailing_zeros() as usize;
    }
    i += 16;
  }
  scan_valid_scalar(b, i)
}

/// Advance `i` across contiguous [`CLASS_VALID`] bytes with the scalar LUT.
#[inline]
pub(super) fn scan_valid_scalar(b: &[u8], mut i: usize) -> usize {
  let len = b.len();
  while i < len && IDENT_BYTE_CLASS[b[i] as usize] == CLASS_VALID {
    i += 1;
  }
  i
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn simd_mask_matches_scalar_for_all_256_bytes_and_lanes() {
    for byte in 0u8..=255 {
      for lane in 0..16 {
        let mut chunk = [b'a'; 16];
        chunk[lane] = byte;
        assert_eq!(
          non_valid_mask_16(&chunk),
          non_valid_mask_16_scalar(&chunk),
          "mismatch for byte=0x{byte:02X} at lane={lane}"
        );
      }
    }

    // All-bad and alternating patterns.
    let mut all_bytes = [0u8; 16];
    for base in (0usize..256).step_by(16) {
      for (k, slot) in all_bytes.iter_mut().enumerate() {
        #[allow(clippy::cast_possible_truncation)]
        {
          *slot = (base + k) as u8;
        }
      }
      assert_eq!(
        non_valid_mask_16(&all_bytes),
        non_valid_mask_16_scalar(&all_bytes),
        "mismatch for block starting at 0x{base:02X}"
      );
    }
  }

  #[test]
  fn scan_valid_from_matches_scalar_across_lengths_and_boundaries() {
    for len in 0..=64 {
      let all_valid = vec![b'a'; len];
      assert_eq!(
        scan_valid_from(&all_valid, 0),
        scan_valid_scalar(&all_valid, 0),
        "all-valid len={len}"
      );

      for pos in [0, 1, 14, 15, 16, 17, 30, 31, 32, 33, len.saturating_sub(1)] {
        if pos >= len {
          continue;
        }
        for bad in [
          0x00u8, 0x20, b'@', b'/', b':', b'#', b'\\', 0x7F, 0x80, 0xFF,
        ] {
          let mut buf = vec![b'a'; len];
          buf[pos] = bad;
          for start in [0, 1, 15, 16, 17] {
            if start > len {
              continue;
            }
            assert_eq!(
              scan_valid_from(&buf, start),
              scan_valid_scalar(&buf, start),
              "len={len} pos={pos} bad=0x{bad:02X} start={start}"
            );
          }
        }
      }
    }
  }
}
