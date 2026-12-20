//! Zero-cost span primitives, domain index newtypes, and flat row records.
//!
//! All parsed lockfile data is stored in contiguous struct-of-arrays tables
//! ([`crate::table`]) using 32-bit byte offsets, byte lengths, and segment-local
//! row indices rather than heap-allocated strings or maps. Hot entry fields stay
//! in one compact row ([`EntryRec`], 56 bytes), while infrequently
//! populated fields live in on-demand side tables ([`ExtrasRec`], [`GraphRec`]).

use crate::ident::Descriptor;

/// Maximum supported byte offset across original and synthetic lockfile text.
///
/// Offsets fit in 32 bits, with `u32::MAX` reserved as the sentinel for
/// [`Span::NONE`], [`ExtrasIdx::NONE`], and [`GraphIdx::NONE`].
pub const MAX_INPUT_LEN: usize = u32::MAX as usize - 1;

/// Validated 32-bit byte offset into [`Text`] (`0..=MAX_INPUT_LEN`).
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ByteOffset(u32);

impl ByteOffset {
  /// Offset zero (start of input).
  pub const ZERO: Self = Self(0);

  /// Sentinel marking an absent [`Span`].
  const NONE_SENTINEL: Self = Self(u32::MAX);

  /// Convert a `usize` offset bounded by [`MAX_INPUT_LEN`].
  #[inline]
  #[must_use]
  #[allow(clippy::cast_possible_truncation)]
  pub const fn from_usize(offset: usize) -> Self {
    debug_assert!(offset <= MAX_INPUT_LEN);
    Self(offset as u32)
  }

  /// Widen to `usize` for slice indexing.
  #[inline]
  #[must_use]
  pub const fn as_usize(self) -> usize {
    self.0 as usize
  }

  /// Non-negative byte distance `self - earlier`, saturating at zero.
  #[inline]
  #[must_use]
  pub const fn distance_from(self, earlier: Self) -> ByteLen {
    ByteLen(self.0.saturating_sub(earlier.0))
  }
}

/// Validated 32-bit byte length (`0..=MAX_INPUT_LEN`).
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ByteLen(u32);

impl ByteLen {
  /// Zero-byte length.
  pub const ZERO: Self = Self(0);

  /// Convert a `usize` byte length bounded by [`MAX_INPUT_LEN`].
  #[inline]
  #[must_use]
  #[allow(clippy::cast_possible_truncation)]
  pub const fn from_usize(len: usize) -> Self {
    debug_assert!(len <= MAX_INPUT_LEN);
    Self(len as u32)
  }

  /// Widen to `usize` for slice indexing and length comparisons.
  #[inline]
  #[must_use]
  pub const fn as_usize(self) -> usize {
    self.0 as usize
  }

  /// Whether this byte length is zero.
  #[inline]
  #[must_use]
  pub const fn is_empty(self) -> bool {
    self.0 == 0
  }
}

/// Saturating byte count reserved in the synthetic resolution arena for one segment.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ArenaLen(usize);

impl ArenaLen {
  /// Zero synthetic bytes.
  pub const ZERO: Self = Self(0);

  /// Add two synthetic byte counts, saturating on `usize` overflow.
  #[inline]
  #[must_use]
  pub const fn saturating_add(self, rhs: Self) -> Self {
    Self(self.0.saturating_add(rhs.0))
  }

  /// Add `bytes` to this synthetic count, saturating on `usize` overflow.
  #[inline]
  #[must_use]
  pub const fn saturating_add_bytes(self, bytes: usize) -> Self {
    Self(self.0.saturating_add(bytes))
  }

  /// Byte count as `usize`.
  #[inline]
  #[must_use]
  pub const fn as_usize(self) -> usize {
    self.0
  }

  /// Whether this count is zero bytes.
  #[inline]
  #[must_use]
  pub const fn is_empty(self) -> bool {
    self.0 == 0
  }
}

/// Borrowed original lockfile text paired with synthetic derived text.
#[derive(Clone, Copy, Debug)]
pub struct Text<'l> {
  pub src: &'l str,
  pub arena: &'l str,
}

impl<'l> Text<'l> {
  /// Pair borrowed lockfile source text with derived arena text.
  #[inline]
  #[must_use]
  pub const fn new(src: &'l str, arena: &'l str) -> Self {
    Self { src, arena }
  }

  /// Slice `[start..end)` from `src` when `start <= src.len()`, or from
  /// `arena` at base `src.len() + 1` otherwise.
  #[inline]
  #[must_use]
  pub fn slice(self, start: usize, end: usize) -> &'l str {
    if start <= self.src.len() {
      self.src.get(start..end).unwrap_or("")
    } else {
      let base = self.src.len() + 1;
      end
        .checked_sub(base)
        .and_then(|arena_end| self.arena.get(start - base..arena_end))
        .unwrap_or("")
    }
  }
}

/// Half-open byte span `start..start + len` into [`Text`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Span {
  pub start: ByteOffset,
  pub len: ByteLen,
}

const _: () = assert!(size_of::<Span>() == 8);

impl Span {
  /// Sentinel representing an absent optional span.
  pub const NONE: Self = Self {
    start: ByteOffset::NONE_SENTINEL,
    len: ByteLen::ZERO,
  };

  /// Transient marker set during compact measurement on entries awaiting
  /// `npmResolutions` arena materialization (`start > MAX_INPUT_LEN`, `!= NONE`).
  pub(crate) const PENDING_NPM: Self = Self {
    start: ByteOffset::NONE_SENTINEL,
    len: ByteLen::from_usize(1),
  };

  /// Construct a span covering `start..end` (`start <= end <= MAX_INPUT_LEN`).
  #[inline]
  #[must_use]
  pub const fn new(start: usize, end: usize) -> Self {
    debug_assert!(start <= end && end <= MAX_INPUT_LEN);
    Self {
      start: ByteOffset::from_usize(start),
      len: ByteLen::from_usize(end - start),
    }
  }

  /// Exclusive end byte offset as `usize`.
  #[inline]
  #[must_use]
  pub const fn end_usize(self) -> usize {
    self.start.as_usize() + self.len.as_usize()
  }

  /// Slice `[start..end)` from `bytes`.
  #[inline]
  #[must_use]
  pub fn slice_bytes(self, bytes: &[u8]) -> &[u8] {
    &bytes[self.start.as_usize()..self.end_usize()]
  }

  /// Read a span guaranteed to lie within `src`.
  #[inline]
  #[must_use]
  pub fn get_src(self, src: &str) -> &str {
    &src[self.start.as_usize()..self.end_usize()]
  }

  /// Read a span from either original or synthetic text.
  #[inline]
  #[must_use]
  pub fn get(self, text: Text<'_>) -> &str {
    text.slice(self.start.as_usize(), self.end_usize())
  }

  /// Read an optional span from either original or synthetic text.
  #[inline]
  #[must_use]
  pub fn opt(self, text: Text<'_>) -> Option<&str> {
    (self != Self::NONE).then(|| self.get(text))
  }

  /// Compare against `expected`, rejecting byte-length mismatches before
  /// touching the backing text.
  #[inline]
  #[must_use]
  pub fn eq_str(self, text: Text<'_>, expected: &str) -> bool {
    self.len.as_usize() == expected.len() && self.get(text) == expected
  }
}

/// Lockfile-wide zero-based entry identifier scoped to one immutable [`Lockfile`](crate::Lockfile) snapshot.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct EntryId(u32);

impl EntryId {
  /// Entry identifier zero.
  pub const ZERO: Self = Self(0);

  /// Construct an entry identifier from its zero-based `u32` ordinal.
  #[inline]
  #[must_use]
  pub const fn new(index: u32) -> Self {
    Self(index)
  }

  /// Convert a `usize` entry index (`<= MAX_INPUT_LEN`).
  #[inline]
  #[must_use]
  #[allow(clippy::cast_possible_truncation)]
  pub const fn from_usize(index: usize) -> Self {
    debug_assert!(index <= MAX_INPUT_LEN);
    Self(index as u32)
  }

  /// Return the underlying zero-based `u32` ordinal.
  #[inline]
  #[must_use]
  pub const fn as_u32(self) -> u32 {
    self.0
  }

  /// Widen to `usize` for dense slot indexing.
  #[inline]
  #[must_use]
  pub const fn index(self) -> usize {
    self.0 as usize
  }
}

/// Physical half-open byte span `[start, start + len)` within the original
/// lockfile source bytes.
///
/// A `SourceSpan` never addresses synthetic arena text.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct SourceSpan {
  start: u32,
  len: u32,
}

const _: () = assert!(size_of::<SourceSpan>() == 8);

impl SourceSpan {
  /// Construct a physical source span from a byte `start` and byte `len`.
  #[inline]
  #[must_use]
  pub const fn new(start: u32, len: u32) -> Self {
    Self { start, len }
  }

  /// Construct a physical source span covering `[start, end)` (`start <= end <= MAX_INPUT_LEN`).
  #[inline]
  #[must_use]
  #[allow(clippy::cast_possible_truncation)]
  pub const fn from_offsets(start: usize, end: usize) -> Self {
    debug_assert!(start <= end && end <= MAX_INPUT_LEN);
    Self {
      start: start as u32,
      len: (end - start) as u32,
    }
  }

  /// Starting byte offset within the original lockfile source.
  #[inline]
  #[must_use]
  pub const fn start(self) -> u32 {
    self.start
  }

  /// Byte length within the original lockfile source.
  #[inline]
  #[must_use]
  pub const fn len(self) -> u32 {
    self.len
  }

  /// Whether this span covers zero bytes.
  #[inline]
  #[must_use]
  pub const fn is_empty(self) -> bool {
    self.len == 0
  }

  /// Exclusive ending byte offset as `usize` (saturating on 32-bit overflow).
  #[inline]
  #[must_use]
  pub const fn end(self) -> usize {
    (self.start as usize).saturating_add(self.len as usize)
  }

  /// Half-open byte range `start..end` for slice indexing.
  #[inline]
  #[must_use]
  pub const fn range(self) -> std::ops::Range<usize> {
    (self.start as usize)..self.end()
  }

  /// Slice the original lockfile bytes covered by this span.
  #[inline]
  #[must_use]
  pub fn slice_bytes(self, src: &[u8]) -> Option<&[u8]> {
    let start = self.start as usize;
    let end = start.checked_add(self.len as usize)?;
    src.get(start..end)
  }

  /// Slice the original lockfile UTF-8 text covered by this span.
  #[inline]
  #[must_use]
  pub fn slice_str(self, src: &str) -> Option<&str> {
    let start = self.start as usize;
    let end = start.checked_add(self.len as usize)?;
    src.get(start..end)
  }
}

/// Physical source span and raw bytes of one `__metadata:` block.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct MetadataBlock<'s> {
  /// Physical byte span of this `__metadata:` block in the original source.
  pub span: SourceSpan,
  /// Exact raw source bytes of this `__metadata:` block.
  pub raw: &'s [u8],
}

/// Lockfile-wide zero-based entry index.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct EntryIdx(u32);

impl EntryIdx {
  /// Entry index zero.
  pub const ZERO: Self = Self(0);

  /// Convert a `usize` entry index (`<= MAX_INPUT_LEN`).
  #[inline]
  #[must_use]
  #[allow(clippy::cast_possible_truncation)]
  pub const fn from_usize(index: usize) -> Self {
    debug_assert!(index <= MAX_INPUT_LEN);
    Self(index as u32)
  }

  /// Widen to `usize`.
  #[inline]
  #[must_use]
  pub const fn as_usize(self) -> usize {
    self.0 as usize
  }
}

/// Segment-local row index into a span table.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RowIdx(u32);

impl RowIdx {
  /// Row index zero.
  pub const ZERO: Self = Self(0);

  /// Convert a `usize` row index (`<= MAX_INPUT_LEN`).
  #[inline]
  #[must_use]
  #[allow(clippy::cast_possible_truncation)]
  pub const fn from_usize(index: usize) -> Self {
    debug_assert!(index <= MAX_INPUT_LEN);
    Self(index as u32)
  }

  /// Widen to `usize`.
  #[inline]
  #[must_use]
  pub const fn as_usize(self) -> usize {
    self.0 as usize
  }
}

/// Half-open segment-local row range `[start, end)` in a span table.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct RowRange {
  pub start: RowIdx,
  pub end: RowIdx,
}

impl RowRange {
  /// Empty `[0, 0)` row range.
  pub const EMPTY: Self = Self {
    start: RowIdx::ZERO,
    end: RowIdx::ZERO,
  };

  /// Construct `[start, end)` from `usize` bounds (`start <= end`).
  #[inline]
  #[must_use]
  pub const fn new(start: usize, end: usize) -> Self {
    debug_assert!(start <= end);
    Self {
      start: RowIdx::from_usize(start),
      end: RowIdx::from_usize(end),
    }
  }

  /// Borrow `rows[start..end]`, or `&[]` if out of bounds.
  #[inline]
  #[must_use]
  pub fn slice<T>(self, rows: &[T]) -> &[T] {
    rows
      .get(self.start.as_usize()..self.end.as_usize())
      .unwrap_or(&[])
  }
}

/// Optional segment-local index into the cold [`ExtrasRec`] side table.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ExtrasIdx(u32);

impl ExtrasIdx {
  /// Sentinel indicating the entry has no cold [`ExtrasRec`].
  pub const NONE: Self = Self(u32::MAX);

  /// Wrap a segment-local `extras` table index (`< u32::MAX`).
  #[inline]
  #[must_use]
  #[allow(clippy::cast_possible_truncation)]
  pub const fn from_usize(index: usize) -> Self {
    debug_assert!(index <= MAX_INPUT_LEN);
    Self(index as u32)
  }

  /// Resolve this index against `rows`, returning `None` when absent.
  #[inline]
  #[must_use]
  pub fn get(self, rows: &[ExtrasRec]) -> Option<&ExtrasRec> {
    if self == Self::NONE {
      None
    } else {
      rows.get(self.0 as usize)
    }
  }
}

/// Optional segment-local index into the [`GraphRec`] side table.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct GraphIdx(u32);

impl GraphIdx {
  /// Sentinel indicating the entry has no [`GraphRec`].
  pub const NONE: Self = Self(u32::MAX);

  /// Wrap a segment-local `graphs` table index (`< u32::MAX`).
  #[inline]
  #[must_use]
  #[allow(clippy::cast_possible_truncation)]
  pub const fn from_usize(index: usize) -> Self {
    debug_assert!(index <= MAX_INPUT_LEN);
    Self(index as u32)
  }

  /// Resolve this index against `rows`, returning [`GraphRec::EMPTY`] when absent.
  #[inline]
  #[must_use]
  pub fn get(self, rows: &[GraphRec]) -> GraphRec {
    if self == Self::NONE {
      GraphRec::EMPTY
    } else {
      rows
        .get(self.0 as usize)
        .copied()
        .unwrap_or(GraphRec::EMPTY)
    }
  }
}

/// Paired package name and version/range/target span.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct NameRange {
  pub name: Span,
  pub range: Span,
}

impl NameRange {
  /// Materialize a borrowed [`Descriptor`] view over `text`.
  #[inline]
  #[must_use]
  pub fn descriptor(self, text: Text<'_>) -> Descriptor<'_> {
    Descriptor::from_text(
      text.slice(self.name.start.as_usize(), self.range.end_usize()),
      self.name.len,
      self.range.start.distance_from(self.name.start),
    )
  }
}

/// Inline `languageName` discriminant stored on [`EntryRec`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Language {
  Unknown,
  Node,
  Custom,
}

/// Compact 1-byte bitfield packing `linkType` and common `languageName` values.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct EntryFlags(u8);

impl EntryFlags {
  const LINK_SOFT: u8 = 1;
  const LANG_SHIFT: u8 = 1;
  const LANG_MASK: u8 = 3 << Self::LANG_SHIFT;
  const RES_PROTO_SHIFT: u8 = 3;
  const RES_PROTO_MASK: u8 = 3 << Self::RES_PROTO_SHIFT;

  /// Whether `linkType` was set to `soft`.
  #[inline]
  #[must_use]
  pub const fn is_link_soft(self) -> bool {
    self.0 & Self::LINK_SOFT != 0
  }

  /// Update the `linkType: soft|hard` bit.
  #[inline]
  pub const fn set_link_soft(&mut self, soft: bool) {
    if soft {
      self.0 |= Self::LINK_SOFT;
    } else {
      self.0 &= !Self::LINK_SOFT;
    }
  }

  /// Read the encoded `languageName` discriminant.
  #[inline]
  #[must_use]
  pub const fn language(self) -> Language {
    match (self.0 & Self::LANG_MASK) >> Self::LANG_SHIFT {
      1 => Language::Node,
      2 => Language::Custom,
      _ => Language::Unknown,
    }
  }

  /// Set the `languageName` discriminant.
  #[inline]
  pub const fn set_language(&mut self, language: Language) {
    let bits = match language {
      Language::Unknown => 0,
      Language::Node => 1,
      Language::Custom => 2,
    };
    self.0 = (self.0 & !Self::LANG_MASK) | (bits << Self::LANG_SHIFT);
  }

  /// Read the cached protocol tag for a derived compact resolution.
  #[inline]
  #[must_use]
  pub const fn res_proto(self) -> ResProto {
    match (self.0 & Self::RES_PROTO_MASK) >> Self::RES_PROTO_SHIFT {
      1 => ResProto::Workspace,
      2 => ResProto::Npm,
      _ => ResProto::Unset,
    }
  }

  /// Set the cached protocol tag for a derived compact resolution.
  #[inline]
  pub const fn set_res_proto(&mut self, proto: ResProto) {
    self.0 = (self.0 & !Self::RES_PROTO_MASK) | ((proto as u8) << Self::RES_PROTO_SHIFT);
  }
}

/// Cached protocol tag for derived compact resolutions (packed into [`EntryFlags`]).
#[repr(u8)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum ResProto {
  /// Explicit or absent resolution; protocol classified lazily on demand.
  #[default]
  Unset = 0,
  /// Derived `workspace:` resolution borrowing a path descriptor.
  Workspace = 1,
  /// Derived `npm:` resolution materialized in the synthetic arena.
  Npm = 2,
}

/// Hot per-entry record (56 bytes, 4-byte aligned: rows are packed, so some
/// straddle a 64-byte cache line).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct EntryRec {
  pub descs: RowRange,
  pub deps: RowRange,
  pub version: Span,
  pub resolution: Span,
  pub checksum: Span,
  pub integrity: Span,
  pub extras: ExtrasIdx,
  pub flags: EntryFlags,
}

const _: () = assert!(size_of::<EntryRec>() == 56);

impl EntryRec {
  /// Empty hot entry record with absent scalar spans and no extras.
  #[inline]
  #[must_use]
  pub const fn empty() -> Self {
    Self {
      descs: RowRange::EMPTY,
      deps: RowRange::EMPTY,
      version: Span::NONE,
      resolution: Span::NONE,
      checksum: Span::NONE,
      integrity: Span::NONE,
      extras: ExtrasIdx::NONE,
      flags: EntryFlags(0),
    }
  }
}

/// Cold per-entry side record populated only when rare fields are present.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ExtrasRec {
  pub peers: RowRange,
  pub bins: RowRange,
  pub dmeta: RowRange,
  pub pmeta: RowRange,
  pub conditions: Span,
  pub language: Span,
  pub graph: GraphIdx,
}

/// Rows belonging to one embedded virtual instance.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct VirtualRec {
  pub name: Span,
  pub overrides: RowRange,
}

/// Segment-local instance-graph rows belonging to one lockfile entry.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct GraphRec {
  pub original_descriptors: RowRange,
  pub overrides: RowRange,
  pub virtuals: RowRange,
}

impl GraphRec {
  /// Empty graph row ranges.
  pub const EMPTY: Self = Self {
    original_descriptors: RowRange::EMPTY,
    overrides: RowRange::EMPTY,
    virtuals: RowRange::EMPTY,
  };
}

/// Row in a `dependenciesMeta` or `peerDependenciesMeta` side table.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct MetaRec {
  /// Dependency package name span.
  pub name: Span,
  /// Packed boolean metadata flags.
  pub meta: PackedMeta,
}

/// Field selector within [`PackedMeta`].
#[repr(u8)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MetaField {
  Built = 0,
  Optional = 2,
  Unplugged = 4,
}

/// Three `Option<bool>` dependency metadata flags packed into two bits each
/// (`0` = `None`, `2` = `Some(false)`, `3` = `Some(true)`).
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct PackedMeta(u8);

impl PackedMeta {
  /// All three flags unset (`None`).
  pub const EMPTY: Self = Self(0);

  /// Return a copy with `field` set to `Some(value)`.
  #[inline]
  #[must_use]
  pub const fn with(self, field: MetaField, value: bool) -> Self {
    let shift = field as u8;
    Self((self.0 & !(3 << shift)) | ((2 | value as u8) << shift))
  }

  /// Unpack `field` as `Option<bool>`.
  #[inline]
  #[must_use]
  pub const fn get(self, field: MetaField) -> Option<bool> {
    match (self.0 >> (field as u8)) & 3 {
      2 => Some(false),
      3 => Some(true),
      _ => None,
    }
  }
}
