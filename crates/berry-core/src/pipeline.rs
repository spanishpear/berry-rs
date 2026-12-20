//! The parse driver: the preamble, then the body in chunks scanned in
//! parallel, each into its own segment of the span tables.
//!
//! Chunks start after a blank line, where Yarn starts every entry. The
//! stitch then walks the chunks in order with the position the sequential
//! loop would be at (the cursor): a chunk starting at the cursor is used as
//! scanned, a chunk behind it (an entry ran across it) is cleared, and a
//! chunk the cursor is inside is scanned again from the cursor. The result
//! is the sequential one for any split.

use crate::error::{Error, ErrorKind};
use crate::options::ParseOptions;
use crate::record::{ArenaLen, ByteOffset, EntryIdx, MAX_INPUT_LEN};
use crate::scan::{self, Capture, Outcome, Preamble, scan_range, scan_range_capture};
use crate::table::{self, SegTabs, Slabs, SpanSlab, SpanWin, SpanWins, Wins};

/// One chunk of the body and its tables (with segment-local row indices).
#[derive(Debug)]
pub struct Segment {
  pub tabs: SegTabs,
  /// Opt-in physical entry start offsets + end sentinel (`Capture` mode only).
  pub(crate) span_win: SpanWin,
  /// Exact synthetic resolution byte count measured for this segment.
  pub(crate) derived: ArenaLen,
  /// Index of the segment's first entry in the lockfile.
  pub base: EntryIdx,
  /// The entries starting in `[start, stop)` belong here.
  pub start: ByteOffset,
  pub stop: ByteOffset,
  pub outcome: Outcome,
  /// Earliest invalid UTF-8 byte offset within `[start, stop)` during fused byte scans.
  pub(crate) utf8_err: Option<ByteOffset>,
}

impl Segment {
  /// Byte length of this segment's half-open `[start, stop)` range.
  const fn len(&self) -> usize {
    self.stop.distance_from(self.start).as_usize()
  }
}

impl Default for Segment {
  fn default() -> Self {
    Self {
      tabs: SegTabs::default(),
      span_win: SpanWin::default(),
      derived: ArenaLen::ZERO,
      base: EntryIdx::ZERO,
      start: ByteOffset::ZERO,
      stop: ByteOffset::ZERO,
      outcome: Outcome::Reached(ByteOffset::ZERO),
      utf8_err: None,
    }
  }
}

/// How to cut the body into chunks.
#[derive(Debug, Clone, Copy)]
pub enum Plan<'p> {
  /// [`auto_chunks`] chunks.
  Auto,
  /// Chunks of about this many bytes, snapped forward to entry boundaries.
  Target(usize),
  /// Chunks starting at these offsets, moved forward to a char boundary;
  /// offsets outside the body or out of order are ignored.
  Starts(&'p [usize]),
}

/// Summary of a completed parallel lockfile scan across `segs[..used]`.
#[derive(Clone, Copy)]
pub struct Run {
  pub pre: Preamble,
  /// Exclusive end byte offset of the primary `__metadata:` block.
  pub meta_end: ByteOffset,
  /// `segs[..used]` hold the populated segments in file order.
  pub used: usize,
  pub len: usize,
  pub entries_end: ByteOffset,
  pub rest_offset: ByteOffset,
  /// Whether physical per-entry source spans were captured in `span_slab`.
  pub captures_spans: bool,
}

/// Parse validated UTF-8 `src` into `slabs` and `segs`, reusing their storage.
pub fn run(
  src: &str,
  slabs: &mut Slabs,
  span_slab: &mut SpanSlab,
  segs: &mut Vec<Segment>,
  plan: Plan<'_>,
  options: ParseOptions,
) -> Result<Run, Error> {
  run_bytes(src.as_bytes(), slabs, span_slab, segs, plan, options, false)
}

/// Parse `b` into `slabs` and `segs`, optionally fusing per-chunk UTF-8
/// validation into each worker's chunk scan while the slice is hot in L1/L2 cache.
///
/// When `check_utf8` is `true`, `plan` must split exclusively after `'\n'`
/// ([`Plan::Auto`] or [`Plan::Target`]); returning `Ok` guarantees that every
/// byte in `b` was validated as UTF-8, and any invalid UTF-8 anywhere in `b`
/// takes precedence over parse errors at the exact `std::str::from_utf8` offset.
pub fn run_bytes(
  b: &[u8],
  slabs: &mut Slabs,
  span_slab: &mut SpanSlab,
  segs: &mut Vec<Segment>,
  plan: Plan<'_>,
  options: ParseOptions,
  check_utf8: bool,
) -> Result<Run, Error> {
  if b.len() > MAX_INPUT_LEN {
    return Err(Error::new(ErrorKind::InputTooLarge, 0));
  }
  let pre = match scan::preamble(b, options) {
    Ok(pre) => {
      if check_utf8 && let Some(at) = crate::utf8::first_invalid_in_chunk(&b[..pre.body.as_usize()])
      {
        return Err(crate::utf8::invalid_utf8(at));
      }
      pre
    }
    Err(err) => {
      if check_utf8 {
        crate::utf8::validate(b)?;
      }
      return Err(err);
    }
  };
  debug_assert!(!check_utf8 || matches!(plan, Plan::Auto | Plan::Target(_)));
  let graph = pre.instance_graph.is_some();
  let n = plan_chunks(b, pre.body.as_usize(), plan, segs);
  let segs = &mut segs[..n];
  place_tables(slabs, segs, graph);
  let captures_spans = options.captures_source_spans();
  let (used, len, entries_end) = if captures_spans {
    place_spans(span_slab, segs);
    scan_capture(b, segs, slabs.wins(), span_slab.wins(), graph, check_utf8);
    if check_utf8 && let Some(at) = segs.iter().find_map(|seg| seg.utf8_err) {
      return Err(crate::utf8::invalid_utf8(at.as_usize()));
    }
    stitch_capture(b, slabs, span_slab, segs, graph)?
  } else {
    scan(b, segs, slabs.wins(), graph, check_utf8);
    if check_utf8 && let Some(at) = segs.iter().find_map(|seg| seg.utf8_err) {
      return Err(crate::utf8::invalid_utf8(at.as_usize()));
    }
    stitch(b, slabs, segs, graph)?
  };
  let tail = b
    .get(entries_end.as_usize()..)
    .unwrap_or(&[])
    .trim_ascii_start();
  let complete_eof = tail.is_empty();
  if captures_spans
    && complete_eof
    && len > 0
    && let Some(last_seg) = segs[..used]
      .iter_mut()
      .rev()
      .find(|seg| !slabs.entries(&seg.tabs).is_empty())
    && let Some(sentinel) = span_slab.get_mut(&mut last_seg.span_win).last_mut()
  {
    *sentinel = ByteOffset::from_usize(b.len());
  }
  let meta_end = if len == 0 && complete_eof {
    ByteOffset::from_usize(b.len())
  } else {
    pre.body
  };
  Ok(Run {
    pre,
    meta_end,
    used,
    len,
    entries_end,
    rest_offset: ByteOffset::from_usize(b.len() - tail.len()),
    captures_spans,
  })
}

/// Target chunk count for the current rayon pool: one on a one-thread pool,
/// otherwise two per thread.
pub fn auto_chunks() -> usize {
  match rayon::current_num_threads() {
    1 => 1,
    threads => 2 * threads,
  }
}

/// Write the chunks of `b[body..]` into `segs[..n]` and return `n >= 1`.
/// Each stop is the next start; the last is `b.len()`.
fn plan_chunks(b: &[u8], body: usize, plan: Plan<'_>, segs: &mut Vec<Segment>) -> usize {
  let target = match plan {
    Plan::Auto => {
      let chunks = auto_chunks();
      segs.reserve(chunks.saturating_sub(segs.len()));
      (b.len() - body).div_ceil(chunks).max(1)
    }
    Plan::Target(target) => target.max(1),
    Plan::Starts(_) => 0,
  };
  let mut n = 0;
  let mut put = |segs: &mut Vec<Segment>, start: usize| {
    if segs.len() == n {
      segs.push(Segment::default());
    }
    segs[n].start = ByteOffset::from_usize(start);
    segs[n].utf8_err = None;
    n += 1;
  };
  put(segs, body);
  match plan {
    Plan::Auto | Plan::Target(_) => {
      let mut start = body;
      while let Some(next) = next_boundary(b, start.saturating_add(target)) {
        put(segs, next);
        start = next;
      }
    }
    Plan::Starts(starts) => {
      let mut last = body;
      for &s in starts {
        let mut s = s;
        while s < b.len() && (b[s] & 0xC0) == 0x80 {
          s += 1;
        }
        if s > last && s < b.len() {
          put(segs, s);
          last = s;
        }
      }
    }
  }
  let end = ByteOffset::from_usize(b.len());
  for i in 0..n {
    segs[i].stop = if i + 1 < n { segs[i + 1].start } else { end };
  }
  n
}

/// The first position at or after `from` that follows a blank line and is
/// not whitespace.
fn next_boundary(b: &[u8], from: usize) -> Option<usize> {
  // A boundary at `p >= from` has its "\n\n" at `p - 2 >= from - 2`.
  let mut at = from.saturating_sub(2);
  loop {
    let i = at + memchr::memmem::find(b.get(at..)?, b"\n\n")?;
    let mut p = i + 2;
    while b.get(p) == Some(&b'\n') {
      p += 1;
    }
    match b.get(p)? {
      b' ' | b'\t' | b'\r' => at = p,
      _ if p >= from => return Some(p),
      _ => at = p - 1,
    }
  }
}

/// Size the slabs and give every chunk its windows.
fn place_tables(slabs: &mut Slabs, segs: &mut [Segment], graph: bool) {
  let mut total = [0; table::TABLES];
  for seg in segs.iter() {
    for (t, w) in total.iter_mut().zip(table::wanted(seg.len(), graph)) {
      *t += w;
    }
  }
  slabs.begin(total);
  for seg in segs.iter_mut() {
    let want = table::wanted(seg.len(), graph);
    slabs.place(&mut seg.tabs, want);
  }
}

/// Scan each chunk into its own windows, in parallel if there are several.
fn scan(b: &[u8], segs: &mut [Segment], wins: Wins<'_>, graph: bool, check_utf8: bool) {
  match segs {
    [] => {}
    [seg] => scan_chunk(b, seg, wins, graph, check_utf8),
    _ => {
      let (left, right) = segs.split_at_mut(segs.len() / 2);
      let (wa, wb) = wins.split_at(&right[0].tabs);
      rayon::join(
        || scan(b, left, wa, graph, check_utf8),
        || scan(b, right, wb, graph, check_utf8),
      );
    }
  }
}

/// Validate `seg` as UTF-8 when `check_utf8` is enabled, then immediately scan
/// its entries while `[seg.start..seg.stop)` is resident in L1/L2 cache.
fn scan_chunk(b: &[u8], seg: &mut Segment, wins: Wins<'_>, graph: bool, check_utf8: bool) {
  if check_utf8 {
    let chunk = &b[seg.start.as_usize()..seg.stop.as_usize()];
    if let Some(rel) = crate::utf8::first_invalid_in_chunk(chunk) {
      seg.utf8_err = Some(ByteOffset::from_usize(seg.start.as_usize() + rel));
      return;
    }
  }
  seg.utf8_err = None;
  let mut ix = seg.tabs.open(wins);
  seg.outcome = scan_range(b, seg.start, seg.stop, &mut ix, graph);
}

/// Walk the chunks with the sequential cursor (see the module docs).
/// Returns `(used segments, entries, entries_end)`.
fn stitch(
  b: &[u8],
  slabs: &mut Slabs,
  segs: &mut [Segment],
  graph: bool,
) -> Result<(usize, usize, ByteOffset), Error> {
  let mut cursor = segs.first().map_or(ByteOffset::ZERO, |s| s.start);
  let mut len = 0usize;
  for (i, seg) in segs.iter_mut().enumerate() {
    seg.base = EntryIdx::from_usize(len);
    if seg.start != cursor {
      if seg.stop <= cursor {
        seg.tabs.clear();
        seg.derived = ArenaLen::ZERO;
        continue;
      }
      repair(b, slabs, seg, cursor, graph);
    }
    len += slabs.entries(&seg.tabs).len();
    match seg.outcome {
      Outcome::Reached(end) => cursor = end,
      Outcome::Stopped(at) => return Ok((i + 1, len, at)),
      Outcome::Failed(e) => return Err(e),
    }
  }
  Ok((segs.len(), len, cursor))
}

/// Scan the chunk again from `cursor`, which is inside it.
#[cold]
#[inline(never)]
fn repair(b: &[u8], slabs: &mut Slabs, seg: &mut Segment, cursor: ByteOffset, graph: bool) {
  seg.start = cursor;
  seg.derived = ArenaLen::ZERO;
  let wins = slabs.wins_for(&seg.tabs);
  scan_chunk(b, seg, wins, graph, false);
}

/// Size the opt-in physical span slab and give every chunk its window (`Capture` mode only).
fn place_spans(span_slab: &mut SpanSlab, segs: &mut [Segment]) {
  let total: usize = segs.iter().map(|seg| table::wanted_spans(seg.len())).sum();
  span_slab.begin(total);
  for seg in segs.iter_mut() {
    let want = table::wanted_spans(seg.len());
    span_slab.place(&mut seg.span_win, want);
  }
}

/// Scan each chunk in parallel while recording physical entry start offsets (`Capture` mode).
fn scan_capture(
  b: &[u8],
  segs: &mut [Segment],
  wins: Wins<'_>,
  span_wins: SpanWins<'_>,
  graph: bool,
  check_utf8: bool,
) {
  match segs {
    [] => {}
    [seg] => scan_chunk_capture(b, seg, wins, span_wins, graph, check_utf8),
    _ => {
      let (left, right) = segs.split_at_mut(segs.len() / 2);
      let (wa, wb) = wins.split_at(&right[0].tabs);
      let (sa, sb) = span_wins.split_at(&right[0].span_win);
      rayon::join(
        || scan_capture(b, left, wa, sa, graph, check_utf8),
        || scan_capture(b, right, wb, sb, graph, check_utf8),
      );
    }
  }
}

/// Validate `seg` as UTF-8 when `check_utf8` is enabled, then scan entries and record spans.
fn scan_chunk_capture(
  b: &[u8],
  seg: &mut Segment,
  wins: Wins<'_>,
  span_wins: SpanWins<'_>,
  graph: bool,
  check_utf8: bool,
) {
  if check_utf8 {
    let chunk = &b[seg.start.as_usize()..seg.stop.as_usize()];
    if let Some(rel) = crate::utf8::first_invalid_in_chunk(chunk) {
      seg.utf8_err = Some(ByteOffset::from_usize(seg.start.as_usize() + rel));
      return;
    }
  }
  seg.utf8_err = None;
  let outcome = {
    let mut ix = seg.tabs.open(wins);
    let mut capture = Capture::new(seg.span_win.open(span_wins));
    scan_range_capture(b, seg.start, seg.stop, &mut ix, graph, &mut capture)
  };
  seg.outcome = outcome;
}

/// Stitch chunks in file order while maintaining physical entry span windows (`Capture` mode).
fn stitch_capture(
  b: &[u8],
  slabs: &mut Slabs,
  span_slab: &mut SpanSlab,
  segs: &mut [Segment],
  graph: bool,
) -> Result<(usize, usize, ByteOffset), Error> {
  let mut cursor = segs.first().map_or(ByteOffset::ZERO, |s| s.start);
  let mut len = 0usize;
  for (i, seg) in segs.iter_mut().enumerate() {
    seg.base = EntryIdx::from_usize(len);
    if seg.start != cursor {
      if seg.stop <= cursor {
        seg.tabs.clear();
        seg.span_win.clear();
        seg.derived = ArenaLen::ZERO;
        continue;
      }
      repair_capture(b, slabs, span_slab, seg, cursor, graph);
    }
    len += slabs.entries(&seg.tabs).len();
    match seg.outcome {
      Outcome::Reached(end) => cursor = end,
      Outcome::Stopped(at) => return Ok((i + 1, len, at)),
      Outcome::Failed(e) => return Err(e),
    }
  }
  Ok((segs.len(), len, cursor))
}

/// Re-scan one chunk from `cursor` while resetting and recapturing its physical spans.
#[cold]
#[inline(never)]
fn repair_capture(
  b: &[u8],
  slabs: &mut Slabs,
  span_slab: &mut SpanSlab,
  seg: &mut Segment,
  cursor: ByteOffset,
  graph: bool,
) {
  seg.start = cursor;
  seg.derived = ArenaLen::ZERO;
  let wins = slabs.wins_for(&seg.tabs);
  let span_wins = span_slab.wins_for(&seg.span_win);
  scan_chunk_capture(b, seg, wins, span_wins, graph, false);
}

#[cfg(test)]
mod tests {
  use super::*;

  fn boundaries(b: &[u8]) -> Vec<usize> {
    (2..=b.len())
      .filter(|&p| &b[p - 2..p] == b"\n\n" && b.get(p).is_some_and(|c| !b" \t\r\n".contains(c)))
      .collect()
  }

  #[test]
  fn next_boundary_is_the_first_boundary_at_or_after() {
    let inputs: [&[u8]; 8] = [
      b"a:\n  x: 1\n\nb:\n  x: 1\n\n\nc:\n\n \nd\n\n\te\n\n",
      b"\n\n\n\nx",
      b"\n\nx\n\ny",
      b"xx\n\n",
      b"",
      b"\n",
      b"\n\n \n\n\r\n\nz",
      "\u{e9}\n\n\u{e9}\n\n\n\u{3000}".as_bytes(),
    ];
    for b in inputs {
      let all = boundaries(b);
      for from in 0..=b.len() + 2 {
        let want = all.iter().copied().find(|&p| p >= from);
        assert_eq!(next_boundary(b, from), want, "{b:?} from {from}");
      }
    }
  }

  fn plan(src: &str, body: usize, p: Plan<'_>) -> Vec<(usize, usize)> {
    let mut segs = Vec::new();
    let n = plan_chunks(src.as_bytes(), body, p, &mut segs);
    segs[..n]
      .iter()
      .map(|s| (s.start.as_usize(), s.stop.as_usize()))
      .collect()
  }

  #[test]
  fn chunk_plans_cover_the_body_in_order() {
    let src = "head\n\na:\n  x: 1\n\nb:\n  x: 1\n\n\u{e9}c:\n  x: 1\n";
    let body = 6;
    let auto = plan(src, body, Plan::Auto);
    assert_eq!(auto[0].0, 6);
    assert_eq!(auto.last().unwrap().1, src.len());
    for w in auto.windows(2) {
      assert!(w[0].0 < w[1].0 && w[0].1 == w[1].0, "auto: {auto:?}");
    }
    for target in [0, 1, 2, 7, 64, 1 << 20, usize::MAX] {
      let p = plan(src, body, Plan::Target(target));
      assert_eq!(p[0].0, 6);
      assert_eq!(p.last().unwrap().1, src.len());
      for w in p.windows(2) {
        assert!(w[0].0 < w[1].0 && w[0].1 == w[1].0, "{target}: {p:?}");
      }
    }
    assert_eq!(plan(src, body, Plan::Target(1)).len(), 3);
    for at in 0..src.len() + 2 {
      let p = plan(src, body, Plan::Starts(&[at, at, 3]));
      assert!(p.iter().all(|&(s, _)| src.is_char_boundary(s)));
      assert_eq!(
        p.len(),
        1 + usize::from(at > body && at < src.len()),
        "{at}"
      );
    }
    // An empty body is one empty chunk.
    assert_eq!(plan("x", 1, Plan::Target(1)), [(1, 1)]);
  }

  const HEAD: &str = "# This file is generated by running \"yarn install\" inside your project.\n# Manual changes might be lost - proceed with caution!\n\n__metadata:\n  version: 8\n  cacheKey: 10\n\n";

  struct Store {
    slabs: Slabs,
    segs: Vec<Segment>,
  }

  fn run_split(src: &str, starts: &[usize]) -> (Store, Result<Run, Error>) {
    let (mut slabs, mut span_slab, mut segs) = (Slabs::default(), SpanSlab::default(), Vec::new());
    let r = run(
      src,
      &mut slabs,
      &mut span_slab,
      &mut segs,
      Plan::Starts(starts),
      ParseOptions::standard(),
    );
    (Store { slabs, segs }, r)
  }

  #[test]
  fn stitch_uses_skips_and_repairs_chunks() {
    let src = format!("{HEAD}a@1:\n  version: 1\n\nb@1:\n  version: 2\n\nc@1:\n  version: 3\n");
    let b = src.find("b@1").unwrap();
    let c = src.find("c@1").unwrap();
    // Chunk starts on entry starts: all used as scanned.
    let (store, r) = run_split(&src, &[b, c]);
    let r = r.unwrap();
    assert_eq!((r.used, r.len), (3, 3));
    let starts: Vec<_> = store
      .segs
      .iter()
      .map(|s| (s.start.as_usize(), s.base.as_usize()))
      .collect();
    assert_eq!(starts, [(HEAD.len(), 0), (b, 1), (c, 2)]);
    // A start inside entry `a` is repaired from the end of `a` (= b).
    let (store, r) = run_split(&src, &[HEAD.len() + 3, c]);
    assert_eq!(r.unwrap().len, 3);
    assert_eq!(store.segs[1].start.as_usize(), b);
    assert_eq!(store.slabs.entries(&store.segs[1].tabs).len(), 1);
    // A chunk inside entry `b` that ends before the cursor is skipped.
    let (store, r) = run_split(&src, &[b, b + 2, b + 4, c]);
    assert_eq!(r.unwrap().len, 3);
    assert_eq!(store.slabs.entries(&store.segs[2].tabs).len(), 0);
    assert_eq!(store.slabs.entries(&store.segs[3].tabs).len(), 0);
    assert_eq!(
      (
        store.segs[4].start.as_usize(),
        store.segs[4].base.as_usize()
      ),
      (c, 2)
    );
  }

  #[test]
  fn first_stop_or_error_in_stitch_order_wins() {
    let src = format!("{HEAD}a@1:\n  version: 1\n\njunk\n\nb@1:\n  bogus: 2\n");
    let junk = src.find("junk").unwrap();
    let b = src.find("b@1").unwrap();
    let (store, r) = run_split(&src, &[junk, b]);
    let r = r.unwrap();
    assert_eq!((r.used, r.len, r.entries_end.as_usize()), (2, 1, junk));
    assert!(matches!(store.segs[2].outcome, Outcome::Failed(_)));
    let src = format!("{HEAD}a@1:\n  bogus: 1\n\njunk\n");
    let junk = src.find("junk").unwrap();
    let (_, r) = run_split(&src, &[junk]);
    assert_eq!(r.err().map(|e| e.kind()), Some(ErrorKind::UnknownProperty));
  }

  #[test]
  fn chunk_counts_follow_the_pool_size() {
    let pool = |n| {
      rayon::ThreadPoolBuilder::new()
        .num_threads(n)
        .build()
        .unwrap()
    };
    pool(8).install(|| assert_eq!(auto_chunks(), 16));
    pool(32).install(|| assert_eq!(auto_chunks(), 64));
    pool(1).install(|| assert_eq!(auto_chunks(), 1));
  }

  #[test]
  fn plans_reuse_segments() {
    let src = "a:\n  x: 1\n\nb:\n  x: 1\n\nc:\n  x: 1\n";
    let mut segs = Vec::new();
    assert_eq!(
      plan_chunks(src.as_bytes(), 0, Plan::Target(1), &mut segs),
      3
    );
    assert_eq!(
      plan_chunks(src.as_bytes(), 0, Plan::Target(usize::MAX), &mut segs),
      1
    );
    assert_eq!(segs.len(), 3);
    assert_eq!(
      (segs[0].start, segs[0].stop),
      (ByteOffset::ZERO, ByteOffset::from_usize(src.len()))
    );
  }
}
