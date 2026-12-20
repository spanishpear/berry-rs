//! Storage of the span tables: one buffer per row kind for a whole parse.
//!
//! Each kind has one [`Slab`] for all segments. Before the scan every
//! segment gets a window of each slab ([`Slabs::place`]); the workers then
//! write their windows in parallel through disjoint `&mut` slices. A parse
//! thus allocates eight standard buffers (or twelve with instance-graph
//! tables) whatever the number of chunks or threads, and none when the
//! buffers are reused. A table that outgrows its window moves to its own
//! `Vec` (the spill).
//!
//! Slabs are never initialized as a whole, so unused window capacity is
//! never touched. Borrowing initialized rows, shared or mutable, uses the
//! invariant on [`Win`] to avoid copying them out of their windows.

use crate::record::{ByteOffset, EntryRec, ExtrasRec, GraphRec, MetaRec, NameRange, VirtualRec};
use std::mem::MaybeUninit;
use std::sync::atomic::{AtomicU64, Ordering};

/// Monotonic generation tag associating [`SegTabs`] windows with a [`Slabs`] allocation.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct SlabEpoch(u64);

/// Source of slab epochs; `0` ([`SlabEpoch::default`]) means "never placed".
static NEXT_EPOCH: AtomicU64 = AtomicU64::new(1);

impl SlabEpoch {
  /// Allocate a fresh non-zero epoch.
  #[inline]
  fn next() -> Self {
    Self(NEXT_EPOCH.fetch_add(1, Ordering::Relaxed))
  }

  /// Return `true` once this slab pool has been assigned an epoch.
  #[inline]
  const fn is_placed(self) -> bool {
    self.0 != 0
  }

  /// Return `true` when both epochs are placed (`!= 0`) and identical.
  #[inline]
  const fn matches(self, other: Self) -> bool {
    self.is_placed() && self.0 == other.0
  }
}

/// # Safety
///
/// Every element of `s` must have been written.
#[inline]
unsafe fn assume_init<T>(s: &[MaybeUninit<T>]) -> &[T] {
  // SAFETY: `MaybeUninit<T>` has the layout of `T`, and the caller
  // guarantees every element is initialized.
  unsafe { &*(std::ptr::from_ref(s) as *const [T]) }
}

/// # Safety
///
/// Every element of `s` must have been initialized.
#[inline]
unsafe fn assume_init_mut<T>(s: &mut [MaybeUninit<T>]) -> &mut [T] {
  // SAFETY: `MaybeUninit<T>` has the layout of `T`; the caller guarantees
  // initialization, and the exclusive input borrow covers the output slice.
  unsafe { &mut *(std::ptr::from_mut(s) as *mut [T]) }
}

/// One segment's part of one table: the window `[off, off + cap)` of its
/// slab, or `spill` once the window overflowed.
///
/// Invariant: if `spilled` is false and the owning [`SegTabs::epoch`] equals
/// the slab's epoch, the slab elements `[off, off + len)` were written during
/// that epoch. [`Slabs::place`] sets `off` and `cap` with `len = 0`, only a
/// [`Table`] over exactly this window raises `len`, and a slab is never
/// replaced without a new epoch.
#[derive(Debug)]
pub struct Win<T> {
  off: usize,
  cap: usize,
  len: usize,
  spilled: bool,
  spill: Vec<T>,
}

impl<T> Default for Win<T> {
  fn default() -> Self {
    Self {
      off: 0,
      cap: 0,
      len: 0,
      spilled: false,
      spill: Vec::new(),
    }
  }
}

impl<T> Win<T> {
  fn clear(&mut self) {
    self.len = 0;
    self.spilled = false;
    self.spill.clear();
  }

  fn spill_bytes(&self) -> usize {
    self.spill.capacity() * size_of::<T>()
  }

  /// Borrow initialized rows in a disjoint part of the owning slab.
  fn get_mut<'w>(
    &'w mut self,
    epoch: SlabEpoch,
    tabs_epoch: SlabEpoch,
    base: usize,
    window: &'w mut [MaybeUninit<T>],
  ) -> &'w mut [T] {
    if self.spilled {
      return &mut self.spill;
    }
    if !epoch.matches(tabs_epoch) {
      return &mut [];
    }
    let Some(start) = self.off.checked_sub(base) else {
      return &mut [];
    };
    match window.get_mut(start..start.saturating_add(self.len)) {
      // SAFETY: the matching epoch and `Win` invariant guarantee that
      // these `len` elements were written. `window` and `self` are exclusively
      // borrowed, and the returned slice cannot outlive either borrow.
      Some(rows) => unsafe { assume_init_mut(rows) },
      None => &mut [],
    }
  }
}

/// A table being written, starting empty. Its length is written back to its
/// [`Win`] on drop.
pub struct Table<'w, T: Copy> {
  /// `win[..len]` is initialized. Empty once spilled.
  win: &'w mut [MaybeUninit<T>],
  len: usize,
  state: &'w mut Win<T>,
}

impl<'w, T: Copy> Table<'w, T> {
  /// `window` is the slab range of `state`, or empty.
  fn new(state: &'w mut Win<T>, window: &'w mut [MaybeUninit<T>]) -> Self {
    state.clear();
    Self {
      win: window,
      len: 0,
      state,
    }
  }

  #[inline]
  pub const fn len(&self) -> usize {
    self.len
  }

  #[inline]
  pub fn push(&mut self, v: T) {
    if let Some(slot) = self.win.get_mut(self.len) {
      slot.write(v);
      self.len += 1;
    } else {
      self.push_spilled(v);
    }
  }

  #[cold]
  #[inline(never)]
  fn push_spilled(&mut self, v: T) {
    if !self.state.spilled {
      let win = std::mem::take(&mut self.win);
      // SAFETY: `push` wrote `win[..len]`.
      let written = unsafe { assume_init(&win[..self.len]) };
      self.state.spill.extend_from_slice(written);
      self.state.spilled = true;
    }
    self.state.spill.push(v);
    self.len += 1;
  }
}

impl<T: Copy> Drop for Table<'_, T> {
  fn drop(&mut self) {
    self.state.len = self.len;
  }
}

/// Number of tables in each segment.
pub const TABLES: usize = 12;

/// Defines the per-kind structs, so that the twelve kinds are listed once.
macro_rules! tables {
  ($($name:ident: $t:ty),* $(,)?) => {
    /// The tables of one segment while it is scanned.
    pub struct Index<'w> {
      $(pub $name: Table<'w, $t>,)*
    }

    /// One segment's windows of every table.
    #[derive(Debug, Default)]
    pub struct SegTabs {
      /// Epoch of the [`Slabs`] the windows were placed in.
      epoch: SlabEpoch,
      $($name: Win<$t>,)*
    }

    impl SegTabs {
      pub fn clear(&mut self) {
        $(self.$name.clear();)*
      }

      /// Number of tables that outgrew their window.
      pub fn spills(&self) -> usize {
        0 $(+ usize::from(self.$name.spilled))*
      }

      pub fn spill_bytes(&self) -> usize {
        0 $(+ self.$name.spill_bytes())*
      }

      /// Open the tables, empty. A window of `wins` that is not exactly
      /// this segment's is not used (the table then spills).
      pub fn open<'w>(&'w mut self, wins: Wins<'w>) -> Index<'w> {
        let ok = self.epoch.matches(wins.epoch);
        Index {
          $($name: {
            let w = &mut self.$name;
            let window = if ok && wins.base.$name == w.off && wins.$name.len() >= w.cap {
              &mut wins.$name[..w.cap]
            } else {
              &mut []
            };
            Table::new(w, window)
          },)*
        }
      }
    }

    /// Mutable windows of every slab over consecutive segments.
    pub struct Wins<'w> {
      epoch: SlabEpoch,
      /// Slab offset of the first element of each slice.
      base: Offsets,
      $($name: &'w mut [MaybeUninit<$t>],)*
    }

    #[derive(Clone, Copy, Default)]
    struct Offsets {
      $($name: usize,)*
    }

    impl<'w> Wins<'w> {
      pub fn none() -> Self {
        Self {
          epoch: SlabEpoch::default(),
          base: Offsets::default(),
          $($name: &mut [],)*
        }
      }

      /// Split before the windows of `at`.
      pub fn split_at(self, at: &SegTabs) -> (Self, Self) {
        let mut left = Self::none();
        let mut right = Self::none();
        left.epoch = self.epoch;
        right.epoch = self.epoch;
        left.base = self.base;
        $({
          let k = at.$name.off.saturating_sub(self.base.$name).min(self.$name.len());
          let (l, r) = self.$name.split_at_mut(k);
          left.$name = l;
          right.$name = r;
          right.base.$name = self.base.$name + k;
        })*
        (left, right)
      }
    }

    /// The table buffers of a parse.
    #[derive(Default)]
    pub struct Slabs {
      epoch: SlabEpoch,
      /// Next free offset of each slab while windows are placed.
      cursor: Offsets,
      $($name: Slab<$t>,)*
    }

    impl Slabs {
      /// Make every slab hold at least `want` elements and start placing
      /// windows from offset 0. A failed allocation leaves the slab empty:
      /// its tables spill.
      pub fn begin(&mut self, want: [usize; TABLES]) {
        let [$($name),*] = want;
        if !self.epoch.is_placed() || $(self.$name.0.len() < $name)||* {
          $(if self.$name.0.len() < $name {
            self.$name = Slab::with_len($name);
          })*
          self.epoch = SlabEpoch::next();
        }
        self.cursor = Offsets::default();
      }

      /// Give `tabs` the next windows of up to `want` elements per kind.
      pub fn place(&mut self, tabs: &mut SegTabs, want: [usize; TABLES]) {
        let [$($name),*] = want;
        tabs.epoch = self.epoch;
        $({
          let w = &mut tabs.$name;
          let off = self.cursor.$name;
          w.off = off;
          w.cap = $name.min(self.$name.0.len().saturating_sub(off));
          w.clear();
          self.cursor.$name = off + w.cap;
        })*
      }

      /// The whole of every slab, to split down to segments.
      pub fn wins(&mut self) -> Wins<'_> {
        Wins {
          epoch: self.epoch,
          base: Offsets::default(),
          $($name: &mut self.$name.0[..],)*
        }
      }

      /// Exactly the windows of `tabs`.
      pub fn wins_for(&mut self, tabs: &SegTabs) -> Wins<'_> {
        if tabs.epoch != self.epoch {
          return Wins::none();
        }
        let mut base = Offsets::default();
        $(base.$name = tabs.$name.off;)*
        Wins {
          epoch: self.epoch,
          base,
          $($name: {
            let w = &tabs.$name;
            self.$name.0.get_mut(w.off..w.off + w.cap).unwrap_or(&mut [])
          },)*
        }
      }

      pub fn capacity_bytes(&self) -> usize {
        0 $(+ self.$name.0.capacity() * size_of::<$t>())*
      }

      $(
        #[inline]
        pub fn $name<'a>(&'a self, tabs: &'a SegTabs) -> &'a [$t] {
          self.$name.get(self.epoch, tabs.epoch, &tabs.$name)
        }
      )*
    }
  };
}

tables! {
  entries: EntryRec,
  descs: NameRange,
  deps: NameRange,
  peers: NameRange,
  bins: NameRange,
  dmeta: MetaRec,
  pmeta: MetaRec,
  extras: ExtrasRec,
  odescs: NameRange,
  overrides: NameRange,
  virts: VirtualRec,
  graphs: GraphRec,
}

impl Slabs {
  /// Split mutable entry windows alongside shared descriptor windows for
  /// parallel resolution updates without allocating or spilling.
  pub fn descs_windows(&mut self) -> EntryRowWindows<'_> {
    EntryRowWindows {
      epoch: self.epoch,
      base: 0,
      entries: &mut self.entries.0,
      rows: &self.descs,
      split_tabs: |tabs| (&mut tabs.entries, &tabs.descs),
    }
  }

  /// Borrow one segment's mutable initialized entries alongside its shared descriptors.
  pub fn entries_and_descs_mut<'w>(
    &'w mut self,
    tabs: &'w mut SegTabs,
  ) -> (&'w mut [EntryRec], &'w [NameRange]) {
    let entries = self
      .entries
      .get_mut(self.epoch, tabs.epoch, &mut tabs.entries);
    let descs = self.descs.get(self.epoch, tabs.epoch, &tabs.descs);
    (entries, descs)
  }

  /// Split mutable entry windows alongside shared dependency windows for
  /// parallel workspace edge hydration without cloning or allocating range vectors.
  pub fn deps_windows(&mut self) -> EntryRowWindows<'_> {
    EntryRowWindows {
      epoch: self.epoch,
      base: 0,
      entries: &mut self.entries.0,
      rows: &self.deps,
      split_tabs: |tabs| (&mut tabs.entries, &tabs.deps),
    }
  }

  /// Mutate a segment's initialized entry rows in place.
  #[cfg(test)]
  pub fn entries_mut<'w>(&'w mut self, tabs: &'w mut SegTabs) -> &'w mut [EntryRec] {
    self
      .entries
      .get_mut(self.epoch, tabs.epoch, &mut tabs.entries)
  }
}

/// Disjoint mutable entry storage paired with a shared [`NameRange`] slab for
/// parallel per-segment updates.
///
/// The slab epoch and absolute base are retained through every split, so
/// even a foreign or incomplete window cannot expose uninitialized rows.
pub struct EntryRowWindows<'w> {
  epoch: SlabEpoch,
  base: usize,
  entries: &'w mut [MaybeUninit<EntryRec>],
  rows: &'w Slab<NameRange>,
  split_tabs: fn(&mut SegTabs) -> (&mut Win<EntryRec>, &Win<NameRange>),
}

impl<'w> EntryRowWindows<'w> {
  /// Split before one segment's entry window for parallel mutation.
  pub fn split_at(self, at: &SegTabs) -> (Self, Self) {
    let offset = at
      .entries
      .off
      .saturating_sub(self.base)
      .min(self.entries.len());
    let (left, right) = self.entries.split_at_mut(offset);
    (
      Self {
        epoch: self.epoch,
        base: self.base,
        entries: left,
        rows: self.rows,
        split_tabs: self.split_tabs,
      },
      Self {
        epoch: self.epoch,
        base: self.base + offset,
        entries: right,
        rows: self.rows,
        split_tabs: self.split_tabs,
      },
    )
  }

  /// Borrow one segment's initialized mutable entries and paired [`NameRange`] rows.
  pub fn rows<'t>(self, tabs: &'t mut SegTabs) -> (&'t mut [EntryRec], &'t [NameRange])
  where
    'w: 't,
  {
    let tabs_epoch = tabs.epoch;
    let (entries_win, rows_win) = (self.split_tabs)(tabs);
    let entries = entries_win.get_mut(self.epoch, tabs_epoch, self.base, self.entries);
    let rows = self.rows.get(self.epoch, tabs_epoch, rows_win);
    (entries, rows)
  }
}

/// One kind's buffer, never initialized as a whole (see [`Win`]).
pub struct Slab<T>(Vec<MaybeUninit<T>>);

impl<T> Default for Slab<T> {
  fn default() -> Self {
    Self(Vec::new())
  }
}

impl<T> Slab<T> {
  /// `n` elements of uninitialized storage, or none if the allocation fails.
  fn with_len(n: usize) -> Self {
    let mut v = Vec::new();
    if v.try_reserve_exact(n).is_ok() {
      v.resize_with(n, MaybeUninit::uninit);
    }
    Self(v)
  }

  #[inline]
  fn get<'a>(&'a self, epoch: SlabEpoch, tabs_epoch: SlabEpoch, w: &'a Win<T>) -> &'a [T] {
    if w.spilled {
      return &w.spill;
    }
    if !epoch.matches(tabs_epoch) {
      return &[];
    }
    match self.0.get(w.off..w.off.saturating_add(w.len)) {
      // SAFETY: same epoch and not spilled: by the invariant on `Win`, these
      // elements were written.
      Some(s) => unsafe { assume_init(s) },
      None => &[],
    }
  }

  /// Borrow only initialized rows, retaining both window and spill storage.
  fn get_mut<'w>(
    &'w mut self,
    epoch: SlabEpoch,
    tabs_epoch: SlabEpoch,
    w: &'w mut Win<T>,
  ) -> &'w mut [T] {
    w.get_mut(epoch, tabs_epoch, 0, &mut self.0)
  }
}

/// Rows to reserve for a chunk of `bytes` bytes, in table order.
///
/// Large lockfiles average about 900 bytes per entry, but their densest
/// chunks have 260, and one dependency line per 41 to 70 bytes. Unused
/// capacity is never touched, so these bounds are generous.
pub const fn wanted(bytes: usize, graph: bool) -> [usize; TABLES] {
  let entries = bytes / 192 + 16;
  let (odescs, overrides, virts, graphs) = if graph {
    (bytes / 128 + 16, bytes / 24 + 16, bytes / 64 + 16, entries)
  } else {
    (0, 0, 0, 0)
  };
  [
    entries,
    entries * 2 + bytes / 256 + 64,
    bytes / 32 + 16,
    bytes / 128 + 32,
    bytes / 128 + 32,
    bytes / 128 + 32,
    bytes / 128 + 32,
    entries,
    odescs,
    overrides,
    virts,
    graphs,
  ]
}

impl SegTabs {
  /// Replace this segment's dependency rows with `rows`, leaving the slab window untouched.
  pub fn replace_deps(&mut self, rows: Vec<NameRange>) {
    self.deps.len = rows.len();
    self.deps.spill = rows;
    self.deps.spilled = true;
  }
}

/// Number of entry start offsets (plus one end sentinel) to reserve for a
/// chunk of `bytes` bytes when opt-in source span capture is enabled.
pub const fn wanted_spans(bytes: usize) -> usize {
  (bytes / 192 + 16) + 1
}

/// One segment's window into the opt-in physical source-span slab.
///
/// Unused (and zero-allocation) on the default `NoCapture` parse path.
#[derive(Debug, Default)]
pub struct SpanWin {
  epoch: SlabEpoch,
  win: Win<ByteOffset>,
}

impl SpanWin {
  /// Clear this segment's recorded entry start offsets while retaining spill capacity.
  #[inline]
  pub fn clear(&mut self) {
    self.win.clear();
  }

  /// Spill allocation bytes held by this window.
  #[inline]
  pub fn spill_bytes(&self) -> usize {
    self.win.spill_bytes()
  }

  /// Whether this window overflowed into its spill `Vec`.
  #[inline]
  pub const fn is_spilled(&self) -> bool {
    self.win.spilled
  }

  /// Open a mutable table over this segment's disjoint slice of `SpanWins`.
  #[allow(clippy::needless_pass_by_value)]
  pub fn open<'w>(&'w mut self, wins: SpanWins<'w>) -> Table<'w, ByteOffset> {
    let ok = self.epoch.matches(wins.epoch);
    let w = &mut self.win;
    let window = if ok && wins.base == w.off && wins.slice.len() >= w.cap {
      &mut wins.slice[..w.cap]
    } else {
      &mut []
    };
    Table::new(w, window)
  }
}

/// Disjoint mutable windows over the opt-in [`SpanSlab`] for parallel chunk scans.
pub struct SpanWins<'w> {
  epoch: SlabEpoch,
  base: usize,
  slice: &'w mut [MaybeUninit<ByteOffset>],
}

impl SpanWins<'_> {
  /// An empty window set (tables opened on it spill if written).
  #[inline]
  pub fn none() -> Self {
    Self {
      epoch: SlabEpoch::default(),
      base: 0,
      slice: &mut [],
    }
  }

  /// Split before `at`'s window.
  #[inline]
  pub fn split_at(self, at: &SpanWin) -> (Self, Self) {
    let k = at.win.off.saturating_sub(self.base).min(self.slice.len());
    let (left, right) = self.slice.split_at_mut(k);
    (
      Self {
        epoch: self.epoch,
        base: self.base,
        slice: left,
      },
      Self {
        epoch: self.epoch,
        base: self.base + k,
        slice: right,
      },
    )
  }
}

/// Parallel disjoint slab for opt-in physical entry start offsets (`Capture` mode only).
///
/// Each committed segment stores `entries + 1` offsets: the start byte offset
/// of each committed entry followed by the segment's final end sentinel.
#[derive(Default)]
pub struct SpanSlab {
  epoch: SlabEpoch,
  cursor: usize,
  data: Slab<ByteOffset>,
}

impl SpanSlab {
  /// Reserve space for at least `want` offsets and reset window placement to 0.
  pub fn begin(&mut self, want: usize) {
    if !self.epoch.is_placed() || self.data.0.len() < want {
      if self.data.0.len() < want {
        self.data = Slab::with_len(want);
      }
      self.epoch = SlabEpoch::next();
    }
    self.cursor = 0;
  }

  /// Place the next window of up to `want` offsets into `win`.
  pub fn place(&mut self, win: &mut SpanWin, want: usize) {
    win.epoch = self.epoch;
    let off = self.cursor;
    win.win.off = off;
    win.win.cap = want.min(self.data.0.len().saturating_sub(off));
    win.win.clear();
    self.cursor = off + win.win.cap;
  }

  /// Borrow the entire slab for splitting across parallel workers.
  pub fn wins(&mut self) -> SpanWins<'_> {
    SpanWins {
      epoch: self.epoch,
      base: 0,
      slice: &mut self.data.0[..],
    }
  }

  /// Borrow only `win`'s window (used during sequential stitch repair).
  pub fn wins_for(&mut self, win: &SpanWin) -> SpanWins<'_> {
    if win.epoch != self.epoch {
      return SpanWins::none();
    }
    let w = &win.win;
    SpanWins {
      epoch: self.epoch,
      base: w.off,
      slice: self.data.0.get_mut(w.off..w.off + w.cap).unwrap_or(&mut []),
    }
  }

  /// Borrow the initialized start offsets (plus trailing sentinel) for `win`.
  #[inline]
  pub fn get<'a>(&'a self, win: &'a SpanWin) -> &'a [ByteOffset] {
    self.data.get(self.epoch, win.epoch, &win.win)
  }

  /// Mutably borrow the initialized offsets for `win` (used to adjust the EOF sentinel).
  #[inline]
  pub fn get_mut<'a>(&'a mut self, win: &'a mut SpanWin) -> &'a mut [ByteOffset] {
    self.data.get_mut(self.epoch, win.epoch, &mut win.win)
  }

  /// Capacity in bytes of the backing slab allocation.
  #[inline]
  pub fn capacity_bytes(&self) -> usize {
    self.data.0.capacity() * size_of::<ByteOffset>()
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::record::{ByteOffset, Span};

  #[test]
  fn graph_capacity_covers_small_and_dense_entries_without_standard_overhead() {
    for bytes in [0, 1, 120, 255, 4_000] {
      let normal = wanted(bytes, false);
      let graph = wanted(bytes, true);
      assert_eq!(&normal[8..], &[0; 4]);
      assert_eq!(&normal[..8], &graph[..8]);
      assert_eq!(graph[11], graph[0]);
      assert!(graph[8..].iter().all(|&capacity| capacity >= 16));
    }
  }

  fn resolution_capacity(entries: usize, descs: usize) -> [usize; TABLES] {
    let mut want = [0; TABLES];
    want[0] = entries;
    want[1] = descs;
    want
  }

  fn fill_entries(slabs: &mut Slabs, tabs: &mut SegTabs) {
    let src = "one@1:\n\nother@2:\n";
    let end = ByteOffset::from_usize(src.len());
    let wins = slabs.wins_for(tabs);
    let mut index = tabs.open(wins);
    assert_eq!(
      crate::scan::scan_range(src.as_bytes(), ByteOffset::ZERO, end, &mut index, false),
      crate::scan::Outcome::Reached(end)
    );
  }

  fn rec(i: usize) -> NameRange {
    NameRange {
      name: Span::new(i, i + 1),
      range: Span::new(i, i + 2),
    }
  }

  fn names(t: &[NameRange]) -> Vec<usize> {
    t.iter().map(|r| r.name.start.as_usize()).collect()
  }

  #[test]
  fn windows_fill_spill_and_read_back() {
    let mut slabs = Slabs::default();
    let mut segs: Vec<SegTabs> = (0..3).map(|_| SegTabs::default()).collect();
    slabs.begin([0, 0, 6, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    for s in &mut segs {
      slabs.place(s, [0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    }
    {
      let (a, rest) = slabs.wins().split_at(&segs[1]);
      let (b, c) = rest.split_at(&segs[2]);
      let [s0, s1, s2] = &mut segs[..] else {
        unreachable!()
      };
      let (mut i0, mut i1, mut i2) = (s0.open(a), s1.open(b), s2.open(c));
      i0.deps.push(rec(1));
      for i in 10..14 {
        i1.deps.push(rec(i)); // overflows after two
      }
      i2.deps.push(rec(20));
      i2.deps.push(rec(21));
    }
    assert_eq!(names(slabs.deps(&segs[0])), [1]);
    assert_eq!(names(slabs.deps(&segs[1])), [10, 11, 12, 13]);
    assert_eq!(names(slabs.deps(&segs[2])), [20, 21]);
    assert_eq!(segs.iter().map(SegTabs::spills).sum::<usize>(), 1);
    // Reopening starts empty.
    {
      let wins = slabs.wins_for(&segs[1]);
      segs[1].open(wins).deps.push(rec(30));
    }
    assert_eq!(names(slabs.deps(&segs[1])), [30]);
    assert_eq!(segs[1].spills(), 0);
    // A new layout in a larger slab invalidates the old placement.
    slabs.begin([0, 0, 100, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    let mut fresh = SegTabs::default();
    slabs.place(&mut fresh, [0, 0, 100, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    assert_eq!(slabs.deps(&segs[0]), []);
    assert_eq!(slabs.deps(&fresh), []);
  }

  #[test]
  fn foreign_or_mismatched_windows_are_not_used() {
    let mut a = Slabs::default();
    let mut b = Slabs::default();
    a.begin([0, 0, 4, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    b.begin([0, 0, 4, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    let mut t = SegTabs::default();
    a.place(&mut t, [0, 0, 4, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    t.open(b.wins()).deps.push(rec(7));
    assert_eq!(t.spills(), 1);
    assert_eq!(names(a.deps(&t)), [7]);
    a.place(&mut t, [0, 0, 4, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    assert_eq!(t.spills(), 0);
    assert_eq!(b.deps(&t), []);
  }

  #[test]
  fn exhausted_or_failed_slabs_give_empty_windows() {
    let mut slabs = Slabs::default();
    slabs.begin([0, 0, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    let (mut first, mut second) = (SegTabs::default(), SegTabs::default());
    slabs.place(&mut first, [0, 0, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    slabs.place(&mut second, [0, 0, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    {
      let (w1, w2) = slabs.wins().split_at(&second);
      let (mut i1, mut i2) = (first.open(w1), second.open(w2));
      i1.deps.push(rec(1));
      i2.deps.push(rec(2));
    }
    assert_eq!((first.spills(), second.spills()), (0, 1));
    assert_eq!(names(slabs.deps(&second)), [2]);
    let mut big = Slabs::default();
    big.begin([0, 0, usize::MAX / 2, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    let mut t = SegTabs::default();
    big.place(&mut t, [0, 0, 10, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    {
      let w = big.wins_for(&t);
      t.open(w).deps.push(rec(3));
    }
    assert_eq!(names(big.deps(&t)), [3]);
  }

  #[test]
  fn mutable_entry_windows_share_descriptors_and_do_not_spill() {
    let mut slabs = Slabs::default();
    let mut tabs = [SegTabs::default(), SegTabs::default()];
    slabs.begin(resolution_capacity(6, 6));
    for tab in &mut tabs {
      slabs.place(tab, resolution_capacity(3, 3));
      fill_entries(&mut slabs, tab);
    }
    let (left, right) = slabs.descs_windows().split_at(&tabs[1]);
    let [first, second] = &mut tabs;
    std::thread::scope(|scope| {
      scope.spawn(|| {
        let (entries, descs) = left.rows(first);
        assert_eq!((entries.len(), descs.len()), (2, 2));
        entries[0].resolution = descs[0].name;
      });
      let (entries, descs) = right.rows(second);
      assert_eq!((entries.len(), descs.len()), (2, 2));
      entries[1].resolution = descs[1].name;
    });
    assert_eq!(
      slabs.entries(&tabs[0])[0].resolution,
      slabs.descs(&tabs[0])[0].name
    );
    assert_eq!(
      slabs.entries(&tabs[1])[1].resolution,
      slabs.descs(&tabs[1])[1].name
    );
    assert_eq!((tabs[0].spills(), tabs[1].spills()), (0, 0));
    slabs.entries_mut(&mut tabs[0])[1].version = Span::new(0, 1);
    assert_eq!(slabs.entries(&tabs[0])[1].version, Span::new(0, 1));
  }

  #[test]
  fn mutation_handles_spills_and_rejects_foreign_or_incomplete_windows() {
    let mut slabs = Slabs::default();
    let mut spilled = SegTabs::default();
    slabs.begin(resolution_capacity(1, 1));
    slabs.place(&mut spilled, resolution_capacity(1, 1));
    fill_entries(&mut slabs, &mut spilled);
    assert_eq!(spilled.spills(), 2);
    let (entries, descs) = slabs.descs_windows().rows(&mut spilled);
    entries[1].resolution = descs[1].name;
    assert_eq!(
      slabs.entries(&spilled)[1].resolution,
      slabs.descs(&spilled)[1].name
    );
    assert_eq!(slabs.entries_mut(&mut spilled).len(), 2);
    assert_eq!(spilled.spills(), 2);

    let mut tabs = SegTabs::default();
    slabs.begin(resolution_capacity(3, 3));
    slabs.place(&mut tabs, resolution_capacity(3, 3));
    assert_eq!(slabs.entries_mut(&mut tabs), []);
    fill_entries(&mut slabs, &mut tabs);
    let mut foreign = Slabs::default();
    foreign.begin(resolution_capacity(3, 3));
    assert_eq!(foreign.entries_mut(&mut tabs), []);
    let (entries, descs) = foreign.descs_windows().rows(&mut tabs);
    assert_eq!(entries, []);
    assert_eq!(descs, []);
    let (empty, _) = slabs.descs_windows().split_at(&tabs);
    assert_eq!(empty.rows(&mut tabs).0, []);

    // Replacing a slab changes its epoch, invalidating prior placements.
    slabs.begin(resolution_capacity(8, 8));
    assert_eq!(slabs.entries_mut(&mut tabs), []);
  }
}
