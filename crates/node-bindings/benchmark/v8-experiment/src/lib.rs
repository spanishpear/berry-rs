//! The Rust half of the local V8 benchmark. Never linked into the N-API addon.
mod tape;

use std::panic::{AssertUnwindSafe, catch_unwind};
use std::slice;

const MAX_SOURCE: usize = 64_000_000;

/// Encode into C++-owned, zero-initialized scratch. The only caller is the
/// synchronous benchmark addon, after copying an immutable V8 string into
/// its own storage. No JS Buffer, callback, or user-supplied tape crosses here.
///
/// # Safety
///
/// Both nonnull pointers must stay valid and their nonempty regions must not
/// overlap. The source must remain immutable and the scratch exclusive for
/// the duration of the call. The caller must not decode on a false return.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn berry_v8_research_encode(
    source: *const u8,
    source_len: usize,
    scratch: *mut u8,
    scratch_len: usize,
) -> bool {
    if source.is_null()
        || scratch.is_null()
        || !(1..=MAX_SOURCE).contains(&source_len)
        || !(128..=32_004_096).contains(&scratch_len)
    {
        return false;
    }
    let source_at = source as usize;
    let scratch_at = scratch as usize;
    if source_at < scratch_at.saturating_add(scratch_len)
        && scratch_at < source_at.saturating_add(source_len)
    {
        return false;
    }
    catch_unwind(AssertUnwindSafe(|| {
        // SAFETY: the sole caller owns two separate fixed-size vectors until
        // the synchronous call returns. Lengths are bounded above.
        let bytes = unsafe { slice::from_raw_parts(source, source_len) };
        if !bytes.is_ascii() {
            return false;
        }
        // SAFETY: the caller zero-initializes and exclusively lends this area.
        let output = unsafe { slice::from_raw_parts_mut(scratch, scratch_len) };
        berry::parse_bytes(bytes).is_ok_and(|lockfile| tape::encode(&lockfile, output))
    }))
    .unwrap_or(false)
}
