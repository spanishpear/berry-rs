//! 16-byte portable SIMD (`wide::i8x16`) and scalar LUT byte classification
//! for single-pass Yarn package ident and locator scanning.
//!
//! A single signed `i8` comparison against `0x21` catches both ASCII control /
//! whitespace bytes (`0x00..=0x20`) and all non-ASCII bytes (`0x80..=0xFF`);
//! six equality checks cover the remaining forbidden/delimiter ASCII bytes
//! (`@`, `/`, `:`, `#`, `\`, `0x7F`).

use wide::i8x16;

/// Byte class for single-pass package ident scanning.
pub(super) const CLASS_VALID: u8 = 0;
const CLASS_INVALID: u8 = 1;
pub(super) const CLASS_NON_ASCII: u8 = 2;

pub(super) const IDENT_BYTE_CLASS: [u8; 256] = {
  let mut table = [CLASS_VALID; 256];
  let mut i = 0usize;
  while i < 256 {
    table[i] = if i <= 0x20
      || i == 0x7F
      || i == b'@' as usize
      || i == b'/' as usize
      || i == b':' as usize
      || i == b'#' as usize
      || i == b'\\' as usize
    {
      CLASS_INVALID
    } else if i >= 0x80 {
      CLASS_NON_ASCII
    } else {
      CLASS_VALID
    };
    i += 1;
  }
  table
};

/// Return a 16-bit mask (in the low 16 bits of `u32`) where bit `k` is `1` iff
/// `chunk[k]` is NOT [`CLASS_VALID`].
#[inline]
pub(super) fn non_valid_mask_16(chunk: &[u8; 16]) -> u32 {
  let v = i8x16::from(chunk.map(u8::cast_signed));
  let m_low_or_non_ascii = v.simd_lt(i8x16::splat(0x21));
  let m_at = v.simd_eq(i8x16::splat(b'@'.cast_signed()));
  let m_sl = v.simd_eq(i8x16::splat(b'/'.cast_signed()));
  let m_co = v.simd_eq(i8x16::splat(b':'.cast_signed()));
  let m_ha = v.simd_eq(i8x16::splat(b'#'.cast_signed()));
  let m_bs = v.simd_eq(i8x16::splat(b'\\'.cast_signed()));
  let m_del = v.simd_eq(i8x16::splat(0x7F));
  let bad = ((m_low_or_non_ascii | m_at) | (m_sl | m_co)) | ((m_ha | m_bs) | m_del);
  bad.to_bitmask()
}

/// Reference scalar 16-byte classifier used in exhaustive SIMD equivalence tests.
#[cfg(test)]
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
/// chunks, an overlapping trailing 16-byte load when `b.len() >= 16`, and a
/// scalar loop for inputs shorter than 16 bytes.
#[inline]
pub(super) fn scan_valid_from(b: &[u8], mut i: usize) -> usize {
  let len = b.len();
  while let Some(chunk) = b.get(i..).and_then(<[u8]>::first_chunk::<16>) {
    let mask = non_valid_mask_16(chunk);
    if mask != 0 {
      return i + mask.trailing_zeros() as usize;
    }
    i += 16;
  }
  if i < len
    && let Some(tail) = b.last_chunk::<16>()
  {
    let mask = non_valid_mask_16(tail) >> (i - (len - 16));
    return if mask != 0 {
      i + mask.trailing_zeros() as usize
    } else {
      len
    };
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

    // Contiguous 16-byte blocks covering 0x00..=0xFF.
    for base in (0usize..256).step_by(16) {
      let all_bytes: [u8; 16] = core::array::from_fn(|k| u8::try_from(base + k).unwrap());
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
