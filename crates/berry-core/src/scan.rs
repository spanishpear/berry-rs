//! The lockfile entry grammar: a byte-cursor scanner for the entries Yarn writes.
//!
//! Each entry begins with a key line of descriptors followed by two-space
//! indented `key: value` properties and four-space indented blocks. Parsed
//! results are written directly as [`crate::record`] rows into the flat span
//! tables of [`crate::table`]. Any text that is not a valid entry stops the
//! scan cleanly ([`Outcome::Stopped`]).

mod preamble;
mod simd;

pub use preamble::{Preamble, preamble};

use crate::error::{Error, ErrorKind};
use crate::record::{
  ByteOffset, EntryRec, ExtrasIdx, ExtrasRec, GraphIdx, GraphRec, Language, MetaField, MetaRec,
  NameRange, PackedMeta, RowRange, Span, VirtualRec,
};
use crate::table::{Index, Table};
use simd::{DefaultMask, Mask64, PairWindow, find, line_end};

/// How the entry loop over one chunk ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Outcome {
  /// Every entry starting in the chunk parsed; the last one ended here (at
  /// or past the chunk end).
  Reached(ByteOffset),
  /// The text at this offset is not an entry.
  Stopped(ByteOffset),
  /// A malformed known construct failed at a specific byte offset.
  Failed(Error),
}

/// Monomorphized sink for physical entry start offsets during scanning.
///
/// [`NoCapture`] is a zero-sized no-op so the default scan loop compiles with
/// zero extra instructions, branches, or register pressure.
pub trait SpanSink {
  /// Record the start byte offset of an entry that was just committed.
  fn record_start(&mut self, pos: ByteOffset);

  /// Record the segment's final valid end offset once the loop terminates.
  fn finish_end(&mut self, end: ByteOffset);
}

/// Zero-cost span sink for the default parse path.
pub struct NoCapture;

impl SpanSink for NoCapture {
  #[inline]
  fn record_start(&mut self, _pos: ByteOffset) {}

  #[inline]
  fn finish_end(&mut self, _end: ByteOffset) {}
}

/// Opt-in span sink writing entry start offsets plus a final end sentinel into
/// a disjoint [`Table`] of [`ByteOffset`] values.
pub struct Capture<'w> {
  starts: Table<'w, ByteOffset>,
}

impl<'w> Capture<'w> {
  /// Wrap a freshly opened segment span table.
  #[inline]
  pub const fn new(starts: Table<'w, ByteOffset>) -> Self {
    Self { starts }
  }
}

impl SpanSink for Capture<'_> {
  #[inline]
  fn record_start(&mut self, pos: ByteOffset) {
    self.starts.push(pos);
  }

  #[inline]
  fn finish_end(&mut self, end: ByteOffset) {
    if self.starts.len() > 0 {
      self.starts.push(end);
    }
  }
}

/// Scan the entries starting in `[start, stop)` of `b` into `ix` without
/// capturing physical source spans.
///
/// An entry whose header starts before `stop` is scanned to completion even
/// when its body runs past `stop`.
pub fn scan_range(
  b: &[u8],
  start: ByteOffset,
  stop: ByteOffset,
  ix: &mut Index<'_>,
  graph_enabled: bool,
) -> Outcome {
  scan_loop::<DefaultMask, NoCapture>(b, start, stop, ix, graph_enabled, &mut NoCapture)
}

/// Scan the entries starting in `[start, stop)` of `b` into `ix` while
/// recording physical start offsets and an end sentinel into `spans`.
pub fn scan_range_capture(
  b: &[u8],
  start: ByteOffset,
  stop: ByteOffset,
  ix: &mut Index<'_>,
  graph_enabled: bool,
  spans: &mut Capture<'_>,
) -> Outcome {
  scan_loop::<DefaultMask, Capture<'_>>(b, start, stop, ix, graph_enabled, spans)
}

/// Generic entry-scanning loop parameterized over the 64-byte structural
/// classifier and the compile-time [`SpanSink`].
#[inline]
fn scan_loop<M: Mask64, S: SpanSink>(
  b: &[u8],
  start: ByteOffset,
  stop: ByteOffset,
  ix: &mut Index<'_>,
  graph_enabled: bool,
  spans: &mut S,
) -> Outcome {
  let mut pos = start.as_usize();
  let stop = stop.as_usize();
  let mut win = PairWindow::<M>::new();
  while pos < stop {
    match entry(b, pos, ix, graph_enabled, &mut win, spans) {
      Ok(next) => pos = next,
      Err(end) => {
        spans.finish_end(ByteOffset::from_usize(pos));
        return end;
      }
    }
  }
  spans.finish_end(ByteOffset::from_usize(pos));
  Outcome::Reached(ByteOffset::from_usize(pos))
}

/// Return `true` when `b[p..]` begins with `prefix`.
#[inline]
fn at(b: &[u8], p: usize, prefix: &[u8]) -> bool {
  b.get(p..).is_some_and(|rest| rest.starts_with(prefix))
}

/// Return the start of the line following the one ending at `le`.
#[inline]
fn next_line(b: &[u8], le: usize) -> usize {
  (le + 1).min(b.len())
}

/// Return a [`Span`] for `b[s..e]` with surrounding `"` bytes stripped.
///
/// Handles the single-quote or unquoted fast path branchlessly and delegates
/// multi-quote edge cases to [`unquote_many`].
#[inline]
fn unquote(b: &[u8], s: usize, e: usize) -> Span {
  let slice = &b[s..e];
  if slice.len() >= 2 {
    let lead = usize::from(slice[0] == b'"');
    let trail = usize::from(slice[slice.len() - 1] == b'"');
    let (ns, ne) = (s + lead, e - trail);
    if ns < ne {
      if b[ns] == b'"' || b[ne - 1] == b'"' {
        return unquote_many(b, s, e);
      }
      return Span::new(ns, ne);
    }
    return Span::new(e, e);
  }
  if slice == b"\"" {
    return Span::new(e, e);
  }
  Span::new(s, e)
}

/// Cold fallback stripping arbitrary runs of leading and trailing `"` bytes.
#[cold]
fn unquote_many(b: &[u8], mut s: usize, mut e: usize) -> Span {
  while s < e && b[s] == b'"' {
    s += 1;
  }
  while e > s && b[e - 1] == b'"' {
    e -= 1;
  }
  Span::new(s, e)
}

/// Known two-space indented property keys on a Berry lockfile entry.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Key {
  Version,
  Resolution,
  LanguageName,
  LinkType,
  Checksum,
  Integrity,
  Conditions,
  Dependencies,
  PeerDependencies,
  Bin,
  DependenciesMeta,
  PeerDependenciesMeta,
  OriginalDescriptors,
  DependencyOverrides,
  Virtuals,
}

impl Key {
  /// Whether this property belongs to the opt-in embedded instance graph.
  #[inline]
  const fn is_graph(self) -> bool {
    matches!(
      self,
      Self::OriginalDescriptors | Self::DependencyOverrides | Self::Virtuals
    )
  }
}

/// Identify the two-space indented property key at `k0` and return its `:` offset
/// using a single byte-discriminated `starts_with` comparison.
#[allow(clippy::inline_always)]
#[inline(always)]
fn known_key(b: &[u8], k0: usize) -> Option<(Key, usize)> {
  let rest = b.get(k0..)?;
  let (lit, key): (&[u8], Key) = match *rest.first()? {
    b'v' if rest.get(1) == Some(&b'e') => (b"version:", Key::Version),
    b'v' => (b"virtuals:", Key::Virtuals),
    b'r' => (b"resolution:", Key::Resolution),
    b'c' if rest.get(1) == Some(&b'h') => (b"checksum:", Key::Checksum),
    b'c' => (b"conditions:", Key::Conditions),
    b'i' => (b"integrity:", Key::Integrity),
    b'l' if rest.get(1) == Some(&b'a') => (b"languageName:", Key::LanguageName),
    b'l' => (b"linkType:", Key::LinkType),
    b'd' => match rest.get(12) {
      Some(b':') => (b"dependencies:", Key::Dependencies),
      Some(b'M') => (b"dependenciesMeta:", Key::DependenciesMeta),
      _ => (b"dependencyOverrides:", Key::DependencyOverrides),
    },
    b'p' if rest.get(16) == Some(&b':') => (b"peerDependencies:", Key::PeerDependencies),
    b'p' => (b"peerDependenciesMeta:", Key::PeerDependenciesMeta),
    b'b' => (b"bin:", Key::Bin),
    b'o' => (b"originalDescriptors:", Key::OriginalDescriptors),
    _ => return None,
  };
  rest.starts_with(lit).then_some((key, k0 + lit.len() - 1))
}

/// In-progress scalar fields accumulated while scanning a single entry.
struct EntryScalars {
  rec: EntryRec,
  conditions: Span,
  language: Span,
}

/// Scan the entry starting at `pos` and return the start of the next entry.
///
/// On `Err`, any side-table rows written while inspecting this entry remain
/// unreferenced because no [`EntryRec`] is pushed.
#[inline]
fn entry<M: Mask64, S: SpanSink>(
  b: &[u8],
  pos: usize,
  ix: &mut Index<'_>,
  graph_enabled: bool,
  win: &mut PairWindow<M>,
  spans: &mut S,
) -> Result<usize, Outcome> {
  let stop = || Outcome::Stopped(ByteOffset::from_usize(pos));
  let (list, list_end, mut p) = key_line(b, pos, win).ok_or_else(stop)?;
  let mut scalars = EntryScalars {
    rec: EntryRec::empty(),
    conditions: Span::NONE,
    language: Span::NONE,
  };
  let mut graph = GraphRec::EMPTY;
  let mut has_graph = false;
  let starts = [
    ix.descs.len(),
    ix.deps.len(),
    ix.peers.len(),
    ix.bins.len(),
    ix.dmeta.len(),
    ix.pmeta.len(),
  ];
  let (odescs_start, virts_start) = (ix.odescs.len(), ix.virts.len());
  descriptors(b, list, list_end, &mut ix.descs).ok_or_else(stop)?;
  while b.get(p..p + 2) == Some(b"  ") {
    let k0 = p + 2;
    let fail = |kind| Outcome::Failed(Error::new(kind, k0));
    let (key, colon) = known_key(b, k0).ok_or_else(|| fail(ErrorKind::UnknownProperty))?;
    if !graph_enabled && key.is_graph() {
      return Err(fail(ErrorKind::UnknownProperty));
    }
    let next = match (key, b.get(colon + 1)) {
      (Key::Dependencies, Some(b'\n')) => pairs::<4, M>(b, colon + 2, &mut ix.deps, win),
      (Key::PeerDependencies, Some(b'\n')) => pairs::<4, M>(b, colon + 2, &mut ix.peers, win),
      (Key::Bin, Some(b'\n')) => pairs::<4, M>(b, colon + 2, &mut ix.bins, win),
      (Key::DependenciesMeta, Some(b'\n')) => meta(b, colon + 2, &mut ix.dmeta),
      (Key::PeerDependenciesMeta, Some(b'\n')) => meta(b, colon + 2, &mut ix.pmeta),
      (Key::OriginalDescriptors, Some(b'\n')) if graph_enabled => {
        let next = original_descriptors(b, colon + 2, &mut ix.odescs);
        graph.original_descriptors = RowRange::new(odescs_start, ix.odescs.len());
        has_graph = true;
        next
      }
      (Key::DependencyOverrides, Some(b'\n')) if graph_enabled => {
        let start = ix.overrides.len();
        let next = pairs::<4, M>(b, colon + 2, &mut ix.overrides, win);
        graph.overrides = RowRange::new(start, ix.overrides.len());
        has_graph = true;
        next
      }
      (Key::Virtuals, Some(b'\n')) if graph_enabled => {
        let next = virtuals(b, colon + 2, &mut ix.overrides, &mut ix.virts, win);
        graph.virtuals = RowRange::new(virts_start, ix.virts.len());
        has_graph = true;
        next
      }
      (_, Some(b' ')) => {
        let le = win.line_end(b, colon + 2);
        scalar_property(b, key, colon + 2..le, pos, k0, &mut scalars)?;
        Some(next_line(b, le))
      }
      _ => None,
    };
    p = next.ok_or_else(stop)?;
  }
  if b.get(p) == Some(&b' ') {
    return Err(stop());
  }
  while b.get(p) == Some(&b'\n') {
    p += 1;
  }
  scalars.rec.descs = RowRange::new(starts[0], ix.descs.len());
  scalars.rec.deps = RowRange::new(starts[1], ix.deps.len());
  let cold_rows = ix.peers.len() != starts[2]
    || ix.bins.len() != starts[3]
    || ix.dmeta.len() != starts[4]
    || ix.pmeta.len() != starts[5];
  if has_graph
    || cold_rows
    || scalars.conditions != Span::NONE
    || scalars.rec.flags.language() == Language::Custom
  {
    scalars.rec.extras = push_extras(
      ix,
      [starts[2], starts[3], starts[4], starts[5]],
      scalars.conditions,
      scalars.language,
      has_graph.then_some(graph),
    );
  }
  ix.entries.push(scalars.rec);
  spans.record_start(ByteOffset::from_usize(pos));
  Ok(p)
}

/// Apply one inline `  key: value` property line to `scalars`.
#[allow(clippy::inline_always)]
#[inline(always)]
fn scalar_property(
  b: &[u8],
  key: Key,
  val: std::ops::Range<usize>,
  pos: usize,
  k0: usize,
  scalars: &mut EntryScalars,
) -> Result<(), Outcome> {
  let (v, le) = (val.start, val.end);
  match key {
    Key::Version => scalars.rec.version = unquote(b, v, le),
    Key::Resolution => scalars.rec.resolution = unquote(b, v, le),
    Key::LanguageName => match &b[v..le] {
      b"node" => scalars.rec.flags.set_language(Language::Node),
      b"unknown" => scalars.rec.flags.set_language(Language::Unknown),
      _ => {
        scalars.rec.flags.set_language(Language::Custom);
        scalars.language = Span::new(v, le);
      }
    },
    Key::Checksum => scalars.rec.checksum = Span::new(v, le),
    Key::Integrity => scalars.rec.integrity = unquote(b, v, le),
    Key::Conditions => scalars.conditions = Span::new(v, le),
    Key::LinkType => match &b[v..le] {
      b"hard" => scalars.rec.flags.set_link_soft(false),
      b"soft" => scalars.rec.flags.set_link_soft(true),
      _ => return Err(Outcome::Failed(Error::new(ErrorKind::InvalidLinkType, k0))),
    },
    _ => return Err(Outcome::Stopped(ByteOffset::from_usize(pos))),
  }
  Ok(())
}

/// Record cold side-table ranges and optional instance-graph metadata.
#[cold]
fn push_extras(
  ix: &mut Index<'_>,
  starts: [usize; 4],
  conditions: Span,
  language: Span,
  graph: Option<GraphRec>,
) -> ExtrasIdx {
  let graph = graph.map_or(GraphIdx::NONE, |rec| {
    let idx = GraphIdx::from_usize(ix.graphs.len());
    ix.graphs.push(rec);
    idx
  });
  let idx = ExtrasIdx::from_usize(ix.extras.len());
  ix.extras.push(ExtrasRec {
    peers: RowRange::new(starts[0], ix.peers.len()),
    bins: RowRange::new(starts[1], ix.bins.len()),
    dmeta: RowRange::new(starts[2], ix.dmeta.len()),
    pmeta: RowRange::new(starts[3], ix.pmeta.len()),
    conditions,
    language,
    graph,
  });
  idx
}

/// Parse the descriptor list header at `pos` (`"a@1, b@2":`, `a@1:`, or
/// wrapped `? "a@1, ..."\n:`) and return `(list_start, list_end, body_pos)`.
#[allow(clippy::inline_always)]
#[inline(always)]
fn key_line<M: Mask64>(
  b: &[u8],
  pos: usize,
  win: &mut PairWindow<M>,
) -> Option<(usize, usize, usize)> {
  let le = win.next_newline(b, pos)?;
  match &b[pos..le] {
    [b'?', b' ', b'"', list @ .., b'"'] if at(b, le + 1, b":\n") => {
      Some((pos + 3, pos + 3 + list.len(), le + 3))
    }
    [b'"', list @ .., b'"', b':'] => Some((pos + 1, pos + 1 + list.len(), le + 1)),
    [list @ .., b':'] => Some((pos, pos + list.len(), le + 1)),
    _ => None,
  }
}

/// Split comma-separated `name@range` items in `b[q..e]` at their first
/// non-leading `@` (preserving scoped `@scope/name` prefixes).
#[allow(clippy::inline_always)]
#[inline(always)]
fn descriptors(b: &[u8], mut q: usize, e: usize, out: &mut Table<'_, NameRange>) -> Option<()> {
  loop {
    let end = find(b',', &b[q..e]).map_or(e, |i| q + i);
    let at = q + 1 + find(b'@', b.get(q + 1..end)?)?;
    let range = b[at + 1..end].trim_ascii_end();
    out.push(NameRange {
      name: Span::new(q, at),
      range: Span::new(at + 1, at + 1 + range.len()),
    });
    if end == e {
      return Some(());
    }
    q = end + 1;
    while q < e && b[q] == b' ' {
      q += 1;
    }
  }
}

/// Return `true` when `b[p..]` begins with `INDENT` ASCII spaces (`4` or `6`).
#[inline]
fn has_indent<const INDENT: usize>(b: &[u8], p: usize) -> bool {
  match INDENT {
    4 => b.get(p..p + 4) == Some(b"    "),
    6 => b.get(p..p + 6) == Some(b"      "),
    _ => b
      .get(p..p + INDENT)
      .is_some_and(|indent| indent.iter().all(|&byte| byte == b' ')),
  }
}

/// Scan `INDENT`-indented `name: value` lines into `out` using the chunk's
/// 64-byte structural bitmask window and return the end offset.
#[inline]
fn pairs<const INDENT: usize, M: Mask64>(
  b: &[u8],
  mut p: usize,
  out: &mut Table<'_, NameRange>,
  win: &mut PairWindow<M>,
) -> Option<usize> {
  while has_indent::<INDENT>(b, p) {
    let s = p + INDENT;
    let colon = win.next_colon(b, s)?;
    if b.get(colon + 1) != Some(&b' ') {
      return None;
    }
    let le = win.line_end(b, colon + 2);
    out.push(NameRange {
      name: unquote(b, s, colon),
      range: unquote(b, colon + 2, le),
    });
    p = next_line(b, le);
  }
  Some(p)
}

/// Scan `    - descriptor` sequence items for `originalDescriptors`.
fn original_descriptors(b: &[u8], mut p: usize, out: &mut Table<'_, NameRange>) -> Option<usize> {
  while at(b, p, b"    - ") {
    let s = p + 6;
    let le = line_end(b, s);
    let item = unquote(b, s, le);
    let q = item.start.as_usize();
    let end = item.end_usize();
    let at = q + 1 + find(b'@', b.get(q + 1..end)?)?;
    out.push(NameRange {
      name: Span::new(q, at),
      range: Span::new(at + 1, end),
    });
    p = next_line(b, le);
  }
  Some(p)
}

/// Scan `    <id>:` virtual instance blocks and their six-space override pairs.
#[inline]
fn virtuals<M: Mask64>(
  b: &[u8],
  mut p: usize,
  overrides: &mut Table<'_, NameRange>,
  out: &mut Table<'_, VirtualRec>,
  win: &mut PairWindow<M>,
) -> Option<usize> {
  while at(b, p, b"    ") {
    if matches!(b.get(p + 4), Some(b' ' | b'\t')) {
      return None;
    }
    let s = p + 4;
    let le = win.line_end(b, s);
    let colon = s + b.get(s..le)?.iter().rposition(|&byte| byte == b':')?;
    let name = unquote(b, s, colon);
    if name.len.is_empty() || b[name.start.as_usize()..name.end_usize()].starts_with(b"virtual:") {
      return None;
    }
    let inline = b.get(colon + 1..le)?;
    p = next_line(b, le);
    let start = overrides.len();
    if inline.is_empty() {
      p = pairs::<6, M>(b, p, overrides, win)?;
    } else if inline != b" {}" {
      return None;
    }
    out.push(VirtualRec {
      name,
      overrides: RowRange::new(start, overrides.len()),
    });
  }
  Some(p)
}

const META_KEYS: [(&[u8], MetaField); 3] = [
  (b"built: ", MetaField::Built),
  (b"optional: ", MetaField::Optional),
  (b"unplugged: ", MetaField::Unplugged),
];

/// Scan a `dependenciesMeta` or `peerDependenciesMeta` block at `p`.
fn meta(b: &[u8], mut p: usize, out: &mut Table<'_, MetaRec>) -> Option<usize> {
  while at(b, p, b"    ") {
    let s = p + 4;
    let le = line_end(b, s);
    if !b[s..le].ends_with(b":") {
      return None;
    }
    let name = unquote(b, s, le - 1);
    p = next_line(b, le);
    let mut m = PackedMeta::EMPTY;
    while at(b, p, b"      ") {
      let le = line_end(b, p + 6);
      let line = &b[p + 6..le];
      let (field, value) = META_KEYS
        .iter()
        .find_map(|&(key, field)| Some((field, line.strip_prefix(key)?)))?;
      m = m.with(field, value == b"true");
      p = next_line(b, le);
    }
    out.push(MetaRec { name, meta: m });
  }
  Some(p)
}

#[cfg(test)]
mod tests {
  use super::preamble::HEADER;
  use super::*;
  use crate::record::Text;
  use crate::{ErrorKind, Lockfile, ParseOptions};

  const HEAD: &str = "# This file is generated by running \"yarn install\" inside your project.\n# Manual changes might be lost - proceed with caution!\n\n__metadata:\n  version: 8\n  cacheKey: 10\n\n";

  const ENTRY: &str = "\"@s/a@npm:^1.0.0, @s/a@npm:^1.1.0 \":\n  version: 1.1.0\n  resolution: \"@s/a@npm:1.1.0\"\n  dependencies:\n    b: \"npm:^2\"\n    \"@s/c\": npm:3\n  peerDependencies:\n    d: \"*\"\n  dependenciesMeta:\n    b:\n      built: true\n      unplugged: false\n  peerDependenciesMeta:\n    d:\n      optional: true\n  bin:\n    a: ./a.js\n  checksum: 10/ab\n  conditions: os=linux\n  languageName: node\n  linkType: soft\n";

  fn parse(body: &str) -> Result<Lockfile<'static>, Error> {
    let src: &'static str = Box::leak(format!("{HEAD}{body}").into_boxed_str());
    crate::parse(src)
  }

  #[test]
  fn every_field_of_an_entry() {
    let lf = parse(&format!("{ENTRY}\nnext@npm:1:\n  version: 2\n")).unwrap();
    assert_eq!((lf.len(), lf.remaining()), (2, ""));
    let e = lf.entry(crate::EntryId::new(0)).unwrap();
    let descs: Vec<_> = e.descriptors().iter().map(|d| d.to_string()).collect();
    assert_eq!(descs, ["@s/a@npm:^1.0.0", "@s/a@npm:^1.1.0"]);
    assert_eq!(e.version(), Some("1.1.0"));
    assert_eq!(
      e.resolution().map(crate::ResolutionView::raw),
      Some("@s/a@npm:1.1.0")
    );
    let deps: Vec<_> = e.dependencies().iter().map(|d| d.to_string()).collect();
    assert_eq!(deps, ["b@npm:^2", "@s/c@npm:3"]);
    assert_eq!(e.peer_dependencies().get("d").unwrap().range(), "*");
    let m = e.dependencies_meta().get("b").unwrap();
    assert_eq!(
      (m.built, m.optional, m.unplugged),
      (Some(true), None, Some(false))
    );
    assert!(e.peer_dependencies_meta().get("d").unwrap().optional);
    assert_eq!(e.bin().get("a"), Some("./a.js"));
    assert_eq!(
      (e.checksum(), e.conditions()),
      (Some("10/ab"), Some("os=linux"))
    );
    assert_eq!(e.language_name(), "node");
    assert_eq!(e.link_type(), crate::LinkType::Soft);
    assert_eq!(
      lf.entry(crate::EntryId::new(1))
        .unwrap()
        .descriptors()
        .first()
        .unwrap()
        .to_string(),
      "next@npm:1"
    );
  }

  #[test]
  fn integrity_is_a_hot_scalar_independent_of_checksum() {
    let lf = parse(
      "a@npm:1:\n  version: 1\n  checksum: 10/ab\n  integrity: sha512-q+Z/9w==\n  languageName: node\n  linkType: hard\n\n\
       b@npm:1:\n  integrity: sha512-x\n\n\
       c@npm:1:\n  checksum: 10/cd\n\n\
       d@npm:1:\n  integrity: \"sha512-q+Z/9w== sha1-AAAA\"\n\n\
       e@npm:1:\n  integrity: \"\"\n",
    )
    .unwrap();
    assert_eq!((lf.len(), lf.remaining()), (5, ""));
    let [both, only, bare, multi, empty] =
      [0, 1, 2, 3, 4].map(|i| lf.entry(crate::EntryId::new(i)).unwrap());
    // Yarn JSON-quotes values that are not plain scalars (e.g. multi-digest
    // SRI); SRI has no characters that need escapes, so stripping is decoding.
    assert_eq!(multi.integrity(), Some("sha512-q+Z/9w== sha1-AAAA"));
    assert_eq!(empty.integrity(), Some(""));
    assert_eq!(
      (both.checksum(), both.integrity()),
      (Some("10/ab"), Some("sha512-q+Z/9w=="))
    );
    assert_eq!(
      (only.checksum(), only.integrity()),
      (None, Some("sha512-x"))
    );
    assert_eq!((bare.checksum(), bare.integrity()), (Some("10/cd"), None));
    assert!(format!("{both:?}").contains(r#"integrity: Some("sha512-q+Z/9w==")"#));
  }

  #[test]
  fn preamble_errors() {
    assert_eq!(
      crate::parse("").unwrap_err().kind(),
      ErrorKind::InvalidHeader
    );
    for meta in [
      "",
      "__metadata:\n",
      "__metadata:\n  version: 8\n",
      "__metadata:\n version: 8\n  cacheKey: 1\n",
    ] {
      let src = format!("{}{meta}", &HEAD[..HEADER.len()]);
      assert_eq!(
        crate::parse(&src).unwrap_err().kind(),
        ErrorKind::InvalidMetadata,
        "{meta:?}"
      );
    }
    let lf = crate::parse("# This file is generated by running \"yarn install\" inside your project.\n# Manual changes might be lost - proceed with caution!\n\n__metadata:\n  version: \"8\"\n  cacheKey: 10c0\n").unwrap();
    assert_eq!(
      (lf.metadata().version, lf.metadata().cache_key),
      ("8", "10c0")
    );
    assert!(lf.is_empty());
  }

  #[test]
  fn wrapped_key_line() {
    let lf = parse("? \"w@npm:1, w@npm:2\"\n:\n  version: 1\n").unwrap();
    assert_eq!(
      lf.entry(crate::EntryId::new(0))
        .unwrap()
        .descriptors()
        .len(),
      2
    );
    assert_eq!(
      lf.entry(crate::EntryId::new(0)).unwrap().version(),
      Some("1")
    );
  }

  #[test]
  fn unknown_keys_and_link_types_are_errors() {
    let e = parse("a@1:\n  version: 1\n  bogus: x\n").unwrap_err();
    assert_eq!(e.kind(), ErrorKind::UnknownProperty);
    assert_eq!(e.offset(), HEAD.len() + 20);
    let e = parse("a@1:\n  linkType: HARD\n").unwrap_err();
    assert_eq!(e.kind(), ErrorKind::InvalidLinkType);
  }

  #[test]
  fn text_that_is_not_an_entry_ends_the_parse() {
    let lf = parse("a@1:\n  version: 1\n\nnot an entry\n").unwrap();
    assert_eq!(lf.len(), 1);
    assert_eq!(lf.remaining(), "not an entry\n");
  }

  #[test]
  fn repeated_graph_blocks_append_in_source_order() {
    let src = HEAD.replace("  cacheKey: 10\n", "  cacheKey: 10\n  instanceGraph: 1\n")
      + "a@npm:1:\n  originalDescriptors:\n    - a@npm:^1\n  virtuals:\n    first: {}\n  originalDescriptors:\n    - b@npm:^2\n  virtuals:\n    second: {}\n";
    let lf = ParseOptions::extended().parse(&src).unwrap();
    let entry = lf.entry(crate::EntryId::new(0)).unwrap();
    assert_eq!(
      entry
        .original_descriptors()
        .iter()
        .map(|descriptor| descriptor.to_string())
        .collect::<Vec<_>>(),
      ["a@npm:^1", "b@npm:^2"]
    );
    assert_eq!(
      entry
        .virtuals()
        .iter()
        .map(crate::graph::VirtualInstance::name)
        .collect::<Vec<_>>(),
      ["first", "second"]
    );
  }

  #[test]
  fn invalid_virtual_headers_stop_at_the_entry() {
    let head = HEAD.replace("  cacheKey: 10\n", "  cacheKey: 10\n  instanceGraph: 1\n");
    for block in [
      "  virtuals:\n      orphan: {}\n",
      "  virtuals:\n    first: {}\n      orphan: {}\n",
      "  virtuals:\n    virtual:peer-one: {}\n",
    ] {
      let src = format!("{head}a@npm:1:\n{block}");
      let lf = ParseOptions::extended().parse(&src).unwrap();
      assert_eq!(lf.len(), 0, "{block:?}");
      assert_eq!(lf.remaining(), &src[head.len()..], "{block:?}");
    }
  }

  #[test]
  fn synthetic_text_inverted_ranges_are_empty() {
    let text = Text::new("source", "synthetic");
    let base = text.src.len() + 1;
    assert_eq!(text.slice(base + 3, base - 1), "");
    assert_eq!(text.slice(base + 3, base + 5), "th");
  }

  #[test]
  fn truncations_and_deletions_never_panic() {
    let src = format!("{HEAD}{ENTRY}\n? \"w@npm:1\"\n:\n  version: 1\n");
    for end in 0..=src.len() {
      if let Some(prefix) = src.get(..end) {
        drop(crate::parse(prefix));
      }
    }
    for i in 0..src.len() {
      let mut s = src.clone();
      s.remove(i);
      drop(crate::parse(&s));
    }
  }

  #[test]
  fn unquote_matches_iterative_stripping_exhaustively() {
    for len in 0..=6 {
      for mask in 0..(1usize << len) {
        let mut buf = vec![b'x'; 3];
        for bit in 0..len {
          buf.push(if (mask >> bit) & 1 == 1 { b'"' } else { b'a' });
        }
        buf.extend_from_slice(b"xxx");
        let (s, e) = (3, 3 + len);
        assert_eq!(unquote(&buf, s, e), unquote_many(&buf, s, e), "{buf:?}");
      }
    }
  }

  #[test]
  fn known_key_recognizes_exact_keys_and_rejects_near_misses() {
    let valid = [
      ("version: 1", Key::Version, 7),
      ("virtuals:\n", Key::Virtuals, 8),
      ("resolution: x", Key::Resolution, 10),
      ("checksum: x", Key::Checksum, 8),
      ("integrity: x", Key::Integrity, 9),
      ("conditions: x", Key::Conditions, 10),
      ("languageName: node", Key::LanguageName, 12),
      ("linkType: hard", Key::LinkType, 8),
      ("dependencies:\n", Key::Dependencies, 12),
      ("dependenciesMeta:\n", Key::DependenciesMeta, 16),
      ("dependencyOverrides:\n", Key::DependencyOverrides, 19),
      ("peerDependencies:\n", Key::PeerDependencies, 16),
      ("peerDependenciesMeta:\n", Key::PeerDependenciesMeta, 20),
      ("bin:\n", Key::Bin, 3),
      ("originalDescriptors:\n", Key::OriginalDescriptors, 19),
    ];
    for (input, expected_key, expected_colon) in valid {
      assert_eq!(
        known_key(input.as_bytes(), 0),
        Some((expected_key, expected_colon))
      );
    }
    for bad in [
      "",
      "version",
      "versions: 1",
      "dependenciesX:\n",
      "dependenciesMetaX:\n",
      "peerDependenciesX:\n",
      "bins:\n",
    ] {
      assert_eq!(known_key(bad.as_bytes(), 0), None, "{bad:?}");
    }
  }

  #[test]
  fn hot_cold_entry_record_and_language_variants() {
    assert_eq!(size_of::<EntryRec>(), 56);
    let lf = parse(
      "a@1:\n  version: 1\n\n\
       b@1:\n  languageName: python\n  languageName: node\n\n\
       c@1:\n  languageName: node\n  languageName: unknown\n\n\
       d@1:\n  languageName: \n\n\
       e@1:\n  languageName: \"node\"\n",
    )
    .unwrap();
    assert_eq!(
      lf.entry(crate::EntryId::new(0)).unwrap().language_name(),
      "unknown"
    );
    assert!(
      lf.entry(crate::EntryId::new(0))
        .unwrap()
        .peer_dependencies()
        .is_empty()
    );
    assert!(lf.entry(crate::EntryId::new(0)).unwrap().bin().is_empty());
    assert!(
      lf.entry(crate::EntryId::new(0))
        .unwrap()
        .dependencies_meta()
        .is_empty()
    );
    assert!(
      lf.entry(crate::EntryId::new(0))
        .unwrap()
        .peer_dependencies_meta()
        .is_empty()
    );
    assert_eq!(lf.entry(crate::EntryId::new(0)).unwrap().conditions(), None);
    assert_eq!(
      lf.entry(crate::EntryId::new(1)).unwrap().language_name(),
      "node"
    );
    assert_eq!(
      lf.entry(crate::EntryId::new(2)).unwrap().language_name(),
      "unknown"
    );
    assert_eq!(
      lf.entry(crate::EntryId::new(3)).unwrap().language_name(),
      ""
    );
    assert_eq!(
      lf.entry(crate::EntryId::new(4)).unwrap().language_name(),
      "\"node\""
    );
  }

  #[test]
  fn meta_packs_three_options() {
    let m = PackedMeta::EMPTY
      .with(MetaField::Built, true)
      .with(MetaField::Unplugged, false);
    assert_eq!(m.get(MetaField::Built), Some(true));
    assert_eq!(m.get(MetaField::Optional), None);
    assert_eq!(m.get(MetaField::Unplugged), Some(false));
    assert_eq!(
      m.with(MetaField::Built, false).get(MetaField::Built),
      Some(false)
    );
  }
}
