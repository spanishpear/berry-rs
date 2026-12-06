//! [`crate::parse_file`]: map or read a lockfile, validate it and parse it.
//!
//! Non-empty regular files are memory-mapped read-only, so the parse reads the
//! page cache directly and validation and chunk scans fault pages in parallel.
//! Empty files, non-regular files (pipes, devices), and files that cannot be
//! mapped fall back to reading into a reusable buffer.
//! See [`crate::parse_file`] for the contract on concurrent writes.

use crate::error::{Error, ErrorKind};
use crate::lockfile::{Buffers, Lockfile, Source};
use crate::options::ParseOptions;
use crate::pipeline::auto_chunks;
use crate::record::MAX_INPUT_LEN;
use memmap2::{Advice, Mmap};
use rayon::prelude::*;
use std::fmt;
use std::fs::File;
use std::io::{self, Read};
use std::path::{Path, PathBuf};

/// A read-only file mapping that was validated as UTF-8 when created.
pub struct MappedText {
  map: Mmap,
}

impl MappedText {
  /// Wrap an `Mmap` whose bytes have all been validated as UTF-8.
  ///
  /// # Safety
  ///
  /// Every byte of `map` must be valid UTF-8, and the underlying file must not
  /// be modified while `Self` is alive.
  #[inline]
  const unsafe fn from_utf8_unchecked(map: Mmap) -> Self {
    Self { map }
  }

  /// Borrow the mapped lockfile bytes as `&str`.
  #[inline]
  pub fn as_str(&self) -> &str {
    // SAFETY: `from_utf8_unchecked` requires that `map` was validated as UTF-8,
    // and `parse_file` documents that callers must not mutate the file while mapped.
    unsafe { std::str::from_utf8_unchecked(&self.map) }
  }
}

/// Error of [`crate::parse_file`].
#[derive(Debug)]
#[non_exhaustive]
pub enum FileError {
  /// Opening, inspecting, mapping or reading the file failed.
  Io {
    /// The path given to `parse_file`.
    path: PathBuf,
    /// The I/O error.
    source: io::Error,
  },
  /// The file was read but is not a valid lockfile (or not UTF-8, or too
  /// large).
  Parse {
    /// The path given to `parse_file`.
    path: PathBuf,
    /// The parse error (kind and byte offset).
    error: Error,
    /// 1-based line of the error offset.
    line: usize,
    /// 1-based column (in characters) of the error offset.
    column: usize,
    /// The message of [`Error::detail`]: the kind plus the offending key or
    /// value, as in [`Error::describe`] for the same input.
    detail: String,
  },
}

impl FileError {
  /// The path given to `parse_file`.
  #[must_use]
  pub fn path(&self) -> &Path {
    match self {
      Self::Io { path, .. } | Self::Parse { path, .. } => path,
    }
  }

  /// The parse error, if this is one.
  #[must_use]
  pub const fn parse_error(&self) -> Option<Error> {
    match self {
      Self::Parse { error, .. } => Some(*error),
      Self::Io { .. } => None,
    }
  }

  /// Construct an I/O [`FileError`] for `path`.
  #[cold]
  #[inline(never)]
  fn io(path: &Path, source: io::Error) -> Self {
    Self::Io {
      path: path.to_owned(),
      source,
    }
  }

  /// `text` is the input, or for invalid UTF-8 at least its valid prefix.
  #[cold]
  #[inline(never)]
  fn parse(path: &Path, error: Error, text: &str) -> Self {
    let (line, column) = error.line_col(text);
    Self::Parse {
      path: path.to_owned(),
      error,
      line,
      column,
      detail: error.detail(text),
    }
  }
}

impl fmt::Display for FileError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Io { path, source } => write!(f, "{}: {source}", path.display()),
      Self::Parse {
        path,
        line,
        column,
        detail,
        ..
      } => write!(f, "{}:{line}:{column}: {detail}", path.display()),
    }
  }
}

impl std::error::Error for FileError {
  fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
    match self {
      Self::Io { source, .. } => Some(source),
      Self::Parse { error, .. } => Some(error),
    }
  }
}

/// Read or map `path`, validate and parse it (see [`crate::parse_file`]).
pub fn parse_file_with(
  path: &Path,
  buffers: &mut Buffers,
  options: ParseOptions,
) -> Result<Lockfile<'static>, FileError> {
  let mut file = File::open(path).map_err(|e| FileError::io(path, e))?;
  let meta = file.metadata().map_err(|e| FileError::io(path, e))?;
  let len = usize::try_from(meta.len()).unwrap_or(usize::MAX);
  if meta.is_file() && len > MAX_INPUT_LEN {
    return Err(too_large(path));
  }
  if meta.is_file()
    && len > 0
    && let Some(lockfile) = map_and_parse(&file, path, buffers, options)?
  {
    return Ok(lockfile);
  }
  read_file(
    &mut file,
    path,
    buffers,
    if meta.is_file() { len } else { 0 },
    options,
  )
}

/// Map `file` and run fused UTF-8 validation + parsing. `Ok(None)`: mapping failed, use `read`.
fn map_and_parse(
  file: &File,
  path: &Path,
  buffers: &mut Buffers,
  options: ParseOptions,
) -> Result<Option<Lockfile<'static>>, FileError> {
  // SAFETY: the mapping is read-only. Another process truncating or
  // rewriting the file would change it under us; `parse_file` documents that
  // the caller must not let that happen while the `Lockfile` is alive.
  let Ok(map) = (unsafe { Mmap::map(file) }) else {
    return Ok(None);
  };
  if map.len() > MAX_INPUT_LEN {
    return Err(too_large(path));
  }
  prefetch(&map);
  Lockfile::parse_raw(map, buffers, options, |validated| {
    // SAFETY: `Lockfile::parse_raw` validated every byte of `validated` as UTF-8.
    Source::Mapped(unsafe { MappedText::from_utf8_unchecked(validated) })
  })
  .map(Some)
  .map_err(|(e, map)| bytes_parse_error(path, e, &map))
}

/// Format `e` against the valid UTF-8 prefix (or full UTF-8 text) of `bytes`.
#[cold]
fn bytes_parse_error(path: &Path, e: Error, bytes: &[u8]) -> FileError {
  let text = if e.kind() == ErrorKind::InvalidUtf8 {
    bytes
      .get(..e.offset())
      .and_then(|b| std::str::from_utf8(b).ok())
      .unwrap_or("")
  } else {
    std::str::from_utf8(bytes).unwrap_or("")
  };
  FileError::parse(path, e, text)
}

/// Fill the page tables of an uncached mapping, one range per parse chunk in
/// parallel. Failed hints are ignored. On a 24 MB lockfile this saves 3 ms
/// when the file is not cached and would cost 0.7 ms when it is.
fn prefetch(map: &Mmap) {
  if looks_cached(map) {
    return;
  }
  let chunks = auto_chunks();
  if chunks == 1 {
    drop(map.advise(Advice::WillNeed));
    return;
  }
  let step = map.len().div_ceil(chunks).max(64 * 1024);
  let ranges = map.len().div_ceil(step);
  (0..ranges).into_par_iter().for_each(|i| {
    let at = (i * step).min(map.len());
    let n = step.min(map.len() - at);
    if n == 0 {
      return;
    }
    #[cfg(target_os = "linux")]
    if map.advise_range(Advice::PopulateRead, at, n).is_ok() {
      return;
    }
    drop(map.advise_range(Advice::WillNeed, at, n));
  });
}

/// Pages of a mapping sampled by [`looks_cached`].
#[cfg(target_os = "linux")]
const CACHE_SAMPLES: usize = 16;

/// `true` if up to [`CACHE_SAMPLES`] pages spread over `map` are all in the
/// page cache (`mincore(2)`, a few microseconds): then nothing needs to be read
/// from the device and a prefetch only costs time. A file that is only
/// partly cached is likely to miss a sample and gets the prefetch. Any
/// `mincore` failure counts as not cached.
#[cfg(target_os = "linux")]
pub fn looks_cached(map: &[u8]) -> bool {
  // Sample offsets are multiples of this, so they are page-aligned for page
  // sizes up to 64 KiB (larger pages make `mincore` fail: not cached).
  const ALIGN: usize = 64 * 1024;
  let stride = (map.len() / CACHE_SAMPLES).max(ALIGN);
  for k in 0..CACHE_SAMPLES {
    let off = (k * stride) / ALIGN * ALIGN;
    if off >= map.len() {
      break;
    }
    let mut v = 0u8;
    // SAFETY: `mincore` only looks up the page of an address (it fails for
    // an unaligned or unmapped one, never reads it) and writes one status
    // byte per page of the length, here exactly one, into `v`.
    let r = unsafe { libc::mincore(map.as_ptr().add(off).cast_mut().cast(), 1, &raw mut v) };
    if r != 0 || v & 1 == 0 {
      return false;
    }
  }
  true
}

/// Without `mincore`, assume a prefetch is worth it.
#[cfg(target_os = "macos")]
pub fn looks_cached(_map: &[u8]) -> bool {
  false
}

/// The `read(2)` path: read into the recycled buffer, then run fused UTF-8 validation and parse.
fn read_file(
  file: &mut File,
  path: &Path,
  buffers: &mut Buffers,
  size_hint: usize,
  options: ParseOptions,
) -> Result<Lockfile<'static>, FileError> {
  let mut text = std::mem::take(&mut buffers.text);
  text.clear();
  let _ = text.try_reserve_exact(size_hint.saturating_add(1));
  if let Err(e) = file.read_to_end(&mut text) {
    text.clear();
    buffers.text = text;
    return Err(FileError::io(path, e));
  }
  if text.len() > MAX_INPUT_LEN {
    text.clear();
    buffers.text = text;
    return Err(too_large(path));
  }
  Lockfile::parse_raw(text, buffers, options, |validated| {
    // SAFETY: `Lockfile::parse_raw` validated every byte of `validated` as UTF-8.
    Source::Owned(unsafe { String::from_utf8_unchecked(validated) })
  })
  .map_err(|(e, mut raw)| {
    let err = bytes_parse_error(path, e, &raw);
    raw.clear();
    buffers.text = raw;
    err
  })
}

/// Construct an [`ErrorKind::InputTooLarge`] [`FileError`] for `path`.
#[cold]
#[inline(never)]
fn too_large(path: &Path) -> FileError {
  FileError::Parse {
    path: path.to_owned(),
    error: Error::new(ErrorKind::InputTooLarge, 0),
    line: 1,
    column: 1,
    detail: ErrorKind::InputTooLarge.as_str().to_owned(),
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use std::io::Write;
  use std::sync::atomic::{AtomicU64, Ordering};

  struct TempFile(PathBuf);

  impl TempFile {
    fn create() -> (Self, File) {
      static NEXT: AtomicU64 = AtomicU64::new(0);
      loop {
        let id = NEXT.fetch_add(1, Ordering::Relaxed);
        let path =
          std::env::temp_dir().join(format!("berry-cached-{}-{id}.txt", std::process::id()));
        match File::create_new(&path) {
          Ok(file) => return (Self(path), file),
          Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => {}
          Err(e) => panic!("could not create isolated test file: {e}"),
        }
      }
    }
  }

  impl Drop for TempFile {
    fn drop(&mut self) {
      drop(std::fs::remove_file(&self.0));
    }
  }

  #[test]
  fn a_file_just_written_and_read_looks_cached() {
    let (temp, mut f) = TempFile::create();
    let line = "x".repeat(99) + "\n";
    for _ in 0..10_000 {
      f.write_all(line.as_bytes()).unwrap();
    }
    drop(f);
    let text = std::fs::read(&temp.0).unwrap();
    let file = File::open(&temp.0).unwrap();
    // SAFETY: test file, written above and not modified while mapped.
    let map = unsafe { Mmap::map(&file) }.unwrap();
    assert_eq!(&map[..], &text[..]);
    if cfg!(target_os = "linux") {
      assert!(looks_cached(&map));
    }
    drop(map);
    drop(temp);
    // Any slice: no crash, no access (heap memory, empty, one byte).
    let _ = looks_cached(&text);
    assert_eq!(looks_cached(&[]), cfg!(target_os = "linux"));
    let _ = looks_cached(&text[1..2]);
  }
}
