//! Fast `package.json` dependency extraction for compact workspace edges.
//!
//! Typical `package.json` manifests are small UTF-8 objects whose dependency
//! tables contain unescaped string keys and values. [`try_scan_manifest_fast`]
//! validates the entire JSON document in one zero-allocation byte pass (with
//! SIMD string scanning and single-byte RFC-8259 escape support on ignored
//! fields such as `"scripts"`) and streams borrowed slices from `"dependencies"`,
//! `"optionalDependencies"`, and `"devDependencies"` in canonical precedence
//! order. Any manifest containing `\uXXXX` escapes, escaped dependency strings,
//! duplicate-key type overwrites, exponent numbers, or invalid JSON falls back
//! to [`extract_workspace_edges_serde`] for exact RFC-8259 diagnostics and
//! semantics.

use super::{WorkspaceEdgeSink, WorkspaceEdgeSource, WorkspaceEdgesError};
use crate::graph::WorkspacePath;
use crate::record::RowIdx;
use serde::de::{Deserializer, IgnoredAny, MapAccess, Visitor};
use serde_json::value::RawValue;
use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap};
use std::fmt;
use std::hash::BuildHasher;
use std::io;
use std::path::PathBuf;

/// Supplies the raw `package.json` text of a workspace.
///
/// Implementations must be safe to call concurrently. Parsing and precedence
/// of dependency fields are handled by the library.
pub trait WorkspaceManifestSource: Sync {
  /// Path to report in I/O, JSON, or conflict errors.
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    workspace.as_path().join("package.json")
  }

  /// Read one manifest; borrowed text need only live for this call.
  ///
  /// # Errors
  ///
  /// Return an [`io::Error`] if the manifest cannot be read or decoded as UTF-8.
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>>;
}

impl WorkspaceManifestSource for BTreeMap<String, String> {
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self
      .get(workspace.as_str())
      .map(|value| Cow::Borrowed(value.as_str()))
      .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "workspace manifest not found"))
  }
}

impl<S: BuildHasher + Sync> WorkspaceManifestSource for HashMap<String, String, S> {
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self
      .get(workspace.as_str())
      .map(|value| Cow::Borrowed(value.as_str()))
      .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "workspace manifest not found"))
  }
}

impl WorkspaceManifestSource for BTreeMap<&str, &str> {
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self
      .get(workspace.as_str())
      .map(|value| Cow::Borrowed(*value))
      .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "workspace manifest not found"))
  }
}

impl<F> WorkspaceManifestSource for F
where
  F: for<'a> Fn(WorkspacePath<'a>) -> io::Result<String> + Sync,
{
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self(workspace).map(Cow::Owned)
  }
}

/// Adapts any [`WorkspaceManifestSource`] into a [`WorkspaceEdgeSource`].
pub(super) struct ManifestEdges<'m, M: ?Sized>(pub(super) &'m M);

impl<M: WorkspaceManifestSource + ?Sized> WorkspaceEdgeSource for ManifestEdges<'_, M> {
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    self.0.manifest_path(workspace)
  }

  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError> {
    let manifest = self
      .0
      .read_manifest(workspace)
      .map_err(|source| WorkspaceEdgesError::Io {
        path: self.manifest_path(workspace),
        source,
      })?;
    extract_workspace_edges(&manifest, || self.manifest_path(workspace), sink)
  }
}

/// Extract workspace dependency edges from `manifest` in Yarn Berry field
/// precedence order (`dependencies`, `optionalDependencies`, `devDependencies`).
pub(super) fn extract_workspace_edges(
  manifest: &str,
  path: impl Fn() -> PathBuf,
  sink: &mut WorkspaceEdgeSink<'_>,
) -> Result<(), WorkspaceEdgesError> {
  if try_scan_manifest_fast(manifest, sink) {
    return Ok(());
  }
  extract_workspace_edges_serde(manifest, path, sink)
}

/// Maximum nesting depth accepted by [`JsonScanner`] before deferring to
/// `serde_json`.
const MAX_FAST_DEPTH: u8 = 48;

/// Maximum byte length of a JSON number accepted by [`JsonScanner`] before
/// deferring to `serde_json`.
const MAX_FAST_NUMBER_LEN: usize = 20;

/// Find the byte index of the first string delimiter or escape/control byte
/// (`"`, `\`, or `< 0x20`) in `bytes`, or `None` if `bytes` ends first.
#[inline]
fn find_str_stop(bytes: &[u8]) -> Option<usize> {
  let mut pos = 0usize;

  #[cfg(all(target_arch = "x86_64", target_feature = "sse2"))]
  {
    use core::arch::x86_64::{
      __m128i, _mm_cmpeq_epi8, _mm_max_epu8, _mm_movemask_epi8, _mm_or_si128, _mm_set1_epi8,
    };
    let (chunks, _) = bytes.as_chunks::<16>();
    // SAFETY: `target_feature = "sse2"` is verified at compile time, and
    // `[u8; 16]` has the exact 16-byte initialized representation of `__m128i`.
    unsafe {
      let quote = _mm_set1_epi8(b'"'.cast_signed());
      let slash = _mm_set1_epi8(b'\\'.cast_signed());
      let ctrl_max = _mm_set1_epi8(0x1F);
      for chunk in chunks {
        let v: __m128i = core::mem::transmute(*chunk);
        let eq_q = _mm_cmpeq_epi8(v, quote);
        let eq_bs = _mm_cmpeq_epi8(v, slash);
        let is_ctrl = _mm_cmpeq_epi8(_mm_max_epu8(v, ctrl_max), ctrl_max);
        let mask =
          _mm_movemask_epi8(_mm_or_si128(_mm_or_si128(eq_q, eq_bs), is_ctrl)).cast_unsigned();
        if mask != 0 {
          return Some(pos + mask.trailing_zeros() as usize);
        }
        pos += 16;
      }
    }
  }

  #[cfg(all(target_arch = "aarch64", target_feature = "neon"))]
  {
    use core::arch::aarch64::{vceqq_u8, vcleq_u8, vdupq_n_u8, vld1q_u8, vmaxvq_u8, vorrq_u8};
    let (chunks, _) = bytes.as_chunks::<16>();
    // SAFETY: `target_feature = "neon"` is verified at compile time, and each
    // `chunk` is a valid `&[u8; 16]` reference with 16 initialized bytes.
    unsafe {
      let quote = vdupq_n_u8(b'"');
      let slash = vdupq_n_u8(b'\\');
      let ctrl_max = vdupq_n_u8(0x1F);
      for chunk in chunks {
        let v = vld1q_u8(chunk.as_ptr());
        let stop = vorrq_u8(
          vorrq_u8(vceqq_u8(v, quote), vceqq_u8(v, slash)),
          vcleq_u8(v, ctrl_max),
        );
        if vmaxvq_u8(stop) != 0 {
          break;
        }
        pos += 16;
      }
    }
  }

  while pos < bytes.len() {
    let b = bytes[pos];
    if b == b'"' || b == b'\\' || b < 0x20 {
      return Some(pos);
    }
    pos += 1;
  }
  None
}

/// Scan `bytes` for the closing `"` of an unescaped JSON string, rejecting `\`
/// escapes and unescaped RFC-8259 control characters (`< 0x20`).
#[inline]
fn find_plain_str_end(bytes: &[u8]) -> Option<usize> {
  let stop = find_str_stop(bytes)?;
  (bytes[stop] == b'"').then_some(stop)
}

/// Zero-allocation byte scanner over validated UTF-8 `package.json` text.
struct JsonScanner<'a> {
  src: &'a str,
  bytes: &'a [u8],
  pos: usize,
}

impl<'a> JsonScanner<'a> {
  /// Wrap `src` at byte position `0`.
  #[inline]
  const fn new(src: &'a str) -> Self {
    Self {
      src,
      bytes: src.as_bytes(),
      pos: 0,
    }
  }

  /// Advance past RFC-8259 insignificant whitespace (` `, `\t`, `\n`, `\r`).
  #[inline]
  fn skip_ws(&mut self) {
    while let Some(&b) = self.bytes.get(self.pos) {
      if matches!(b, b' ' | b'\n' | b'\r' | b'\t') {
        self.pos += 1;
      } else {
        break;
      }
    }
  }

  /// Consume `expected` if it is the next byte.
  #[inline]
  fn eat(&mut self, expected: u8) -> bool {
    if self.bytes.get(self.pos) == Some(&expected) {
      self.pos += 1;
      true
    } else {
      false
    }
  }

  /// Consume an exact literal keyword (`true`, `false`, or `null`).
  #[inline]
  fn eat_literal(&mut self, lit: &[u8]) -> Option<()> {
    if self.bytes.get(self.pos..)?.starts_with(lit) {
      self.pos += lit.len();
      Some(())
    } else {
      None
    }
  }

  /// Parse an unescaped JSON string literal and return its inner `&str`.
  ///
  /// Returns `None` if any `\` escape or unescaped control byte (`< 0x20`) is
  /// encountered so the `serde_json` fallback can decode or reject it.
  #[inline]
  fn plain_str(&mut self) -> Option<&'a str> {
    if !self.eat(b'"') {
      return None;
    }
    let start = self.pos;
    let rel = find_plain_str_end(&self.bytes[start..])?;
    let end = start + rel;
    self.pos = end + 1;
    Some(&self.src[start..end])
  }

  /// Validate and skip a JSON string literal on an ignored manifest field,
  /// accepting standard single-byte RFC-8259 escapes (`\"`, `\\`, `\/`, `\b`,
  /// `\f`, `\n`, `\r`, `\t`) without allocating. `\uXXXX` or invalid escapes
  /// return `None` so `serde_json` handles surrogate/hex validation.
  #[inline]
  fn skip_ignored_str(&mut self) -> Option<()> {
    if !self.eat(b'"') {
      return None;
    }
    loop {
      let stop = find_str_stop(&self.bytes[self.pos..])?;
      self.pos += stop;
      match self.bytes[self.pos] {
        b'"' => {
          self.pos += 1;
          return Some(());
        }
        b'\\' => {
          let escaped = *self.bytes.get(self.pos + 1)?;
          if matches!(
            escaped,
            b'"' | b'\\' | b'/' | b'b' | b'f' | b'n' | b'r' | b't'
          ) {
            self.pos += 2;
          } else {
            return None;
          }
        }
        _ => return None,
      }
    }
  }

  /// Validate and skip a plain integer or decimal JSON number without
  /// exponents. Numbers with `e`/`E` or >20 bytes defer to `serde_json`.
  fn skip_number(&mut self) -> Option<()> {
    let start = self.pos;
    let _ = self.eat(b'-');
    match *self.bytes.get(self.pos)? {
      b'0' => {
        self.pos += 1;
        if matches!(self.bytes.get(self.pos), Some(b'0'..=b'9')) {
          return None;
        }
      }
      b'1'..=b'9' => {
        self.pos += 1;
        while matches!(self.bytes.get(self.pos), Some(b'0'..=b'9')) {
          self.pos += 1;
        }
      }
      _ => return None,
    }
    if self.eat(b'.') {
      if !matches!(self.bytes.get(self.pos), Some(b'0'..=b'9')) {
        return None;
      }
      self.pos += 1;
      while matches!(self.bytes.get(self.pos), Some(b'0'..=b'9')) {
        self.pos += 1;
      }
    }
    if matches!(self.bytes.get(self.pos), Some(b'e' | b'E')) {
      return None;
    }
    (self.pos - start <= MAX_FAST_NUMBER_LEN).then_some(())
  }

  /// Validate and skip one arbitrary JSON value on an ignored manifest field.
  fn skip_value(&mut self, depth: u8) -> Option<()> {
    if depth > MAX_FAST_DEPTH {
      return None;
    }
    self.skip_ws();
    match *self.bytes.get(self.pos)? {
      b'"' => self.skip_ignored_str(),
      b'{' => {
        self.pos += 1;
        self.skip_ws();
        if self.eat(b'}') {
          return Some(());
        }
        loop {
          self.skip_ignored_str()?;
          self.skip_ws();
          if !self.eat(b':') {
            return None;
          }
          self.skip_value(depth + 1)?;
          self.skip_ws();
          if self.eat(b',') {
            self.skip_ws();
            continue;
          }
          return self.eat(b'}').then_some(());
        }
      }
      b'[' => {
        self.pos += 1;
        self.skip_ws();
        if self.eat(b']') {
          return Some(());
        }
        loop {
          self.skip_value(depth + 1)?;
          self.skip_ws();
          if self.eat(b',') {
            self.skip_ws();
            continue;
          }
          return self.eat(b']').then_some(());
        }
      }
      b't' => self.eat_literal(b"true"),
      b'f' => self.eat_literal(b"false"),
      b'n' => self.eat_literal(b"null"),
      b'-' | b'0'..=b'9' => self.skip_number(),
      _ => None,
    }
  }

  /// Validate a dependency map (`{ "pkg": "range", ... }`) whose keys and
  /// values are all plain unescaped strings, returning its raw slice.
  fn dep_object_span(&mut self) -> Option<&'a str> {
    self.skip_ws();
    let start = self.pos;
    if !self.eat(b'{') {
      return None;
    }
    self.skip_ws();
    if self.eat(b'}') {
      return Some(&self.src[start..self.pos]);
    }
    loop {
      self.plain_str()?;
      self.skip_ws();
      if !self.eat(b':') {
        return None;
      }
      self.skip_ws();
      self.plain_str()?;
      self.skip_ws();
      if self.eat(b',') {
        self.skip_ws();
        continue;
      }
      if self.eat(b'}') {
        return Some(&self.src[start..self.pos]);
      }
      return None;
    }
  }
}

/// Stream `(name, range)` pairs out of a slice previously validated by
/// [`JsonScanner::dep_object_span`].
fn emit_validated_dep_object(raw: &str, sink: &mut WorkspaceEdgeSink<'_>) {
  let mut sc = JsonScanner::new(raw);
  let _ = sc.eat(b'{');
  sc.skip_ws();
  if sc.eat(b'}') {
    return;
  }
  while let Some(name) = sc.plain_str() {
    sc.skip_ws();
    let _ = sc.eat(b':');
    sc.skip_ws();
    let Some(range) = sc.plain_str() else {
      break;
    };
    sink.push(name, range);
    sc.skip_ws();
    if sc.eat(b',') {
      sc.skip_ws();
    } else {
      break;
    }
  }
}

/// Validate `manifest` in a single zero-allocation pass and emit workspace
/// dependency edges when top-level keys and dependency tables are plain
/// unescaped strings. Returns `false` without mutating `sink` when the
/// `serde_json` fallback is required.
fn try_scan_manifest_fast(manifest: &str, sink: &mut WorkspaceEdgeSink<'_>) -> bool {
  let mut sc = JsonScanner::new(manifest);
  sc.skip_ws();
  if !sc.eat(b'{') {
    return false;
  }
  sc.skip_ws();
  let mut deps: Option<&str> = None;
  let mut opt_deps: Option<&str> = None;
  let mut dev_deps: Option<&str> = None;

  if !sc.eat(b'}') {
    loop {
      let Some(key) = sc.plain_str() else {
        return false;
      };
      sc.skip_ws();
      if !sc.eat(b':') {
        return false;
      }
      match key {
        "dependencies" => match sc.dep_object_span() {
          Some(raw) => deps = Some(raw),
          None => return false,
        },
        "optionalDependencies" => match sc.dep_object_span() {
          Some(raw) => opt_deps = Some(raw),
          None => return false,
        },
        "devDependencies" => match sc.dep_object_span() {
          Some(raw) => dev_deps = Some(raw),
          None => return false,
        },
        _ => {
          if sc.skip_value(1).is_none() {
            return false;
          }
        }
      }
      sc.skip_ws();
      if sc.eat(b',') {
        sc.skip_ws();
        continue;
      }
      if !sc.eat(b'}') {
        return false;
      }
      break;
    }
  }

  sc.skip_ws();
  if sc.pos != sc.bytes.len() {
    return false;
  }

  for block in [deps, opt_deps, dev_deps].into_iter().flatten() {
    emit_validated_dep_object(block, sink);
  }
  true
}

/// Full `serde_json` fallback handling string escape sequences, duplicate keys
/// that overwrite invalid values, and exact diagnostic formatting.
fn extract_workspace_edges_serde(
  manifest: &str,
  path: impl Fn() -> PathBuf,
  sink: &mut WorkspaceEdgeSink<'_>,
) -> Result<(), WorkspaceEdgesError> {
  let malformed = |detail| WorkspaceEdgesError::Manifest {
    path: path(),
    detail,
  };
  let fields: ManifestFields<'_> =
    serde_json::from_str(manifest).map_err(|error| malformed(error.to_string()))?;
  for (field, raw) in [
    ("dependencies", fields.dependencies),
    ("optionalDependencies", fields.optional_dependencies),
    ("devDependencies", fields.dev_dependencies),
  ] {
    let Some(raw) = raw else {
      continue;
    };
    if !raw.get().trim_start().starts_with('{') {
      return Err(malformed(format!("{field} must be an object")));
    }
    let mut rows: DependencyRows<'_> =
      serde_json::from_str(raw.get()).map_err(|error| malformed(error.to_string()))?;
    // JSON objects keep only the final value of a duplicate key. Check types
    // only after deduplication, so overwritten malformed values do not fail.
    rows.0.sort_unstable_by(|left, right| {
      left
        .name
        .0
        .cmp(&right.name.0)
        .then_with(|| right.order.cmp(&left.order))
    });
    rows.0.dedup_by(|left, right| left.name.0 == right.name.0);
    for row in rows.0 {
      let range: JsonStr<'_> = serde_json::from_str(row.raw.get())
        .map_err(|_| malformed(format!("{field}.{} must be a string", row.name.0)))?;
      sink.push(&row.name.0, &range.0);
    }
  }
  Ok(())
}

/// Borrowed-when-unescaped JSON string wrapper for `serde_json` deserialization.
struct JsonStr<'de>(Cow<'de, str>);

impl<'de> serde::Deserialize<'de> for JsonStr<'de> {
  fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct StrVisitor;

    impl<'de> Visitor<'de> for StrVisitor {
      type Value = JsonStr<'de>;

      fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a string")
      }

      fn visit_borrowed_str<E: serde::de::Error>(self, value: &'de str) -> Result<Self::Value, E> {
        Ok(JsonStr(Cow::Borrowed(value)))
      }

      fn visit_str<E: serde::de::Error>(self, value: &str) -> Result<Self::Value, E> {
        Ok(JsonStr(Cow::Owned(value.to_owned())))
      }

      fn visit_string<E: serde::de::Error>(self, value: String) -> Result<Self::Value, E> {
        Ok(JsonStr(Cow::Owned(value)))
      }
    }

    deserializer.deserialize_str(StrVisitor)
  }
}

/// Unparsed dependency key/value entry paired with its source arrival order.
struct RawDepRow<'de> {
  name: JsonStr<'de>,
  raw: &'de RawValue,
  order: RowIdx,
}

/// Sequence of raw dependency object entries prior to last-wins deduplication.
struct DependencyRows<'de>(Vec<RawDepRow<'de>>);

impl<'de> serde::Deserialize<'de> for DependencyRows<'de> {
  fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct RowsVisitor;

    impl<'de> Visitor<'de> for RowsVisitor {
      type Value = DependencyRows<'de>;

      fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a dependency object")
      }

      fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
        let mut rows = Vec::with_capacity(map.size_hint().unwrap_or(16));
        while let Some(name) = map.next_key::<JsonStr<'de>>()? {
          let order = RowIdx::from_usize(rows.len());
          rows.push(RawDepRow {
            name,
            raw: map.next_value::<&'de RawValue>()?,
            order,
          });
        }
        Ok(DependencyRows(rows))
      }
    }

    deserializer.deserialize_map(RowsVisitor)
  }
}

/// Top-level `package.json` dependency tables captured as borrowed [`RawValue`]s.
#[derive(Default)]
struct ManifestFields<'de> {
  dependencies: Option<&'de RawValue>,
  optional_dependencies: Option<&'de RawValue>,
  dev_dependencies: Option<&'de RawValue>,
}

impl<'de> serde::Deserialize<'de> for ManifestFields<'de> {
  fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct FieldsVisitor;

    impl<'de> Visitor<'de> for FieldsVisitor {
      type Value = ManifestFields<'de>;

      fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a package.json object")
      }

      fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
        let mut fields = ManifestFields::default();
        while let Some(name) = map.next_key::<JsonStr<'de>>()? {
          match name.0.as_ref() {
            "dependencies" => fields.dependencies = Some(map.next_value()?),
            "optionalDependencies" => fields.optional_dependencies = Some(map.next_value()?),
            "devDependencies" => fields.dev_dependencies = Some(map.next_value()?),
            _ => {
              map.next_value::<IgnoredAny>()?;
            }
          }
        }
        Ok(fields)
      }
    }

    deserializer.deserialize_map(FieldsVisitor)
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::options::ParseOptions;
  use crate::workspace::StagedEdges;
  use crate::workspace::tests::{names, source};
  use std::path::Path;

  #[test]
  fn manifest_field_precedence_and_all_in_memory_adapters() {
    let src = source("");
    let manifest = r#"{
      "dependencies": {"shared": "workspace:^", "kept": "workspace:*", "removed": "workspace:*"},
      "optionalDependencies": {"shared": "workspace:~", "removed": "npm:2"},
      "devDependencies": {"shared": "workspace:.", "dev": "workspace:packages/dev"},
      "peerDependencies": {"peerOnly": "workspace:*"}
    }"#;
    let expected = [
      ("dev".into(), "workspace:packages/dev".into()),
      ("kept".into(), "workspace:*".into()),
      ("shared".into(), "workspace:.".into()),
    ];
    let map = BTreeMap::from([("packages/app".to_owned(), manifest.to_owned())]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&map)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    assert!(
      hydrated
        .entry(crate::EntryId::new(0))
        .unwrap()
        .dependencies()
        .get("removed")
        .is_none()
    );
    assert!(
      hydrated
        .entry(crate::EntryId::new(0))
        .unwrap()
        .dependencies()
        .get("peerOnly")
        .is_none()
    );

    let hash: HashMap<_, _> = map.into_iter().collect();
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&hash)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    let borrowed = BTreeMap::from([("packages/app", manifest)]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&borrowed)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    let callback = |_: WorkspacePath<'_>| Ok(manifest.to_owned());
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&callback)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    let trait_object: &dyn WorkspaceManifestSource = &borrowed;
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(trait_object)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
  }

  #[test]
  fn manifest_strings_borrow_when_possible_and_decode_escapes() {
    let src = source("");
    let manifest = r#"{
      "devDependencies": {"shared": "workspace:.", "new": "workspace:\u005e"},
      "dependencies": {"shared": "workspace:^", "renamed": "workspace:*"},
      "dependencies": {"shared": "workspace:~", "escaped\u004eame": "workspace:."},
      "optionalDependencies": {"shared": "npm:1", "renamed": "workspace:~"},
      "ignored": {"nested": ["any", {"value": true, "num": -12.5, "zero": 0, "nil": null, "off": false}]}
    }"#;
    let provider = BTreeMap::from([("packages/app", manifest)]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&provider)
      .unwrap();
    assert_eq!(
      names(&hydrated),
      [
        ("escapedName".into(), "workspace:.".into()),
        ("new".into(), "workspace:^".into()),
        ("renamed".into(), "workspace:~".into()),
        ("shared".into(), "workspace:.".into()),
      ]
    );
  }

  #[test]
  fn fast_manifest_scanner_handles_escaped_ignored_fields_without_serde_fallback() {
    let src = source("");
    let fast_manifest = r#"{
      "name": "@scope/app",
      "private": true,
      "version": "0.0.0",
      "description": "Line 1\nLine 2\t\"quoted\" \\ \/ \b \f \r",
      "scripts": {
        "build": "node -e \"console.log('hi\\\\there')\" && tsc",
        "escaped\"key": "echo \"ok\""
      },
      "description": "Fast lockfile hydration — café naïve résumé über straße",
      "config": {"port": 8080, "ratio": -0.25, "zero": 0, "emptyObj": {}, "emptyArr": [], "list": [true, false, null, "plain"]},
      "devDependencies": {"shared": "workspace:.", "dev": "workspace:packages/dev"},
      "dependencies": {"shared": "workspace:^", "kept": "workspace:*", "removed": "workspace:*"},
      "dependencies": {"shared": "workspace:~", "kept": "workspace:*", "removed": "workspace:*"},
      "optionalDependencies": {"shared": "npm:1", "removed": "npm:2"}
    }"#;
    let mut staged = StagedEdges::default();
    assert!(
      try_scan_manifest_fast(fast_manifest, &mut WorkspaceEdgeSink { edges: &mut staged }),
      "single-byte escapes in scripts/description must stay on the fast scanner"
    );

    let unicode_script =
      r#"{"scripts":{"build":"\u006eode"},"dependencies":{"local":"workspace:^"}}"#;
    let mut staged_unicode = StagedEdges::default();
    assert!(
      !try_scan_manifest_fast(
        unicode_script,
        &mut WorkspaceEdgeSink {
          edges: &mut staged_unicode,
        }
      ),
      "unicode escapes must defer to serde_json"
    );

    let map = BTreeMap::from([("packages/app", fast_manifest)]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&map)
      .unwrap();
    assert_eq!(
      names(&hydrated),
      [
        ("dev".into(), "workspace:packages/dev".into()),
        ("kept".into(), "workspace:*".into()),
        ("shared".into(), "workspace:.".into()),
      ]
    );
  }

  #[test]
  fn overwritten_invalid_manifest_values_match_json_object_semantics() {
    let src = source("");
    let provider = BTreeMap::from([(
      "packages/app",
      r#"{"dependencies":null,"dependencies":{"kept":false,"kept":"workspace:^"}}"#,
    )]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&provider)
      .unwrap();
    assert_eq!(names(&hydrated), [("kept".into(), "workspace:^".into())]);

    let invalid = BTreeMap::from([(
      "packages/app",
      r#"{"dependencies":{"kept":"workspace:^","kept":false}}"#,
    )]);
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&invalid)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Manifest { .. }));
    assert!(
      error
        .to_string()
        .contains("dependencies.kept must be a string")
    );
  }

  #[test]
  fn malformed_manifests_and_io_errors_report_the_manifest_path() {
    let src = source("");
    for json in [
      "null",
      "{",
      r#"{"a": 01}"#,
      r#"{"a": 1.} "#,
      r#"{"a": 1} trailing"#,
      r#"{"scripts": {"bad": "\x"}}"#,
      r#"{"dependencies":[]}"#,
      r#"{"optionalDependencies":{"bad":42}}"#,
      r#"{"devDependencies":null}"#,
    ] {
      let map = BTreeMap::from([("packages/app", json)]);
      let error = ParseOptions::extended()
        .parse(&src)
        .unwrap()
        .with_workspace_manifests(&map)
        .unwrap_err();
      assert!(
        matches!(error, WorkspaceEdgesError::Manifest { .. }),
        "{json}"
      );
      assert_eq!(error.path(), Some(Path::new("packages/app/package.json")));
    }
    let missing: BTreeMap<&str, &str> = BTreeMap::new();
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&missing)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Io { .. }));
    assert_eq!(error.path(), Some(Path::new("packages/app/package.json")));
  }
}
