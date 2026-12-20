//! Owned, zero-`unsafe`, non-SipHash posting index wrapping `Lockfile<'static>`.
//!
//! Keys are stored as compact [`Span`] byte offsets into `lockfile.source()`
//! inside flat power-of-two linear-probing tables so `OwnedIndex` is
//! `Send + Sync + 'static` with zero self-referential borrows and zero `String`
//! allocations.

use crate::index::{Duplicate, DuplicatePolicy, GroupKey, IndexOptions};
use crate::lockfile::{Entries, Lockfile};
use crate::record::{EntryId, SourceSpan, Span};
use crate::view::EntryView;
use std::collections::HashMap;
use std::fmt;
use std::hash::{BuildHasher, Hasher};

/// Fast non-cryptographic 64-bit `FxHash` hasher (zero external dependencies).
#[derive(Default, Clone, Copy)]
pub struct FxHasher {
  hash: u64,
}

const FX_SEED: u64 = 0x517c_c1b7_2722_0a95;

impl FxHasher {
  #[inline]
  fn add_word(&mut self, word: u64) {
    self.hash = (self.hash.rotate_left(5) ^ word).wrapping_mul(FX_SEED);
  }
}

impl Hasher for FxHasher {
  #[inline]
  fn finish(&self) -> u64 {
    self.hash
  }

  #[inline]
  fn write(&mut self, mut bytes: &[u8]) {
    while bytes.len() >= 8 {
      let word = u64::from_ne_bytes([
        bytes[0], bytes[1], bytes[2], bytes[3], bytes[4], bytes[5], bytes[6], bytes[7],
      ]);
      self.add_word(word);
      bytes = &bytes[8..];
    }
    if bytes.len() >= 4 {
      let word = u32::from_ne_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]);
      self.add_word(u64::from(word));
      bytes = &bytes[4..];
    }
    if bytes.len() >= 2 {
      let word = u16::from_ne_bytes([bytes[0], bytes[1]]);
      self.add_word(u64::from(word));
      bytes = &bytes[2..];
    }
    if let Some(&last) = bytes.first() {
      self.add_word(u64::from(last));
    }
  }

  #[inline]
  fn write_u8(&mut self, i: u8) {
    self.add_word(u64::from(i));
  }

  #[inline]
  fn write_u16(&mut self, i: u16) {
    self.add_word(u64::from(i));
  }

  #[inline]
  fn write_u32(&mut self, i: u32) {
    self.add_word(u64::from(i));
  }

  #[inline]
  fn write_u64(&mut self, i: u64) {
    self.add_word(i);
  }

  #[inline]
  fn write_usize(&mut self, i: usize) {
    self.add_word(i as u64);
  }
}

/// [`BuildHasher`] producing [`FxHasher`].
#[derive(Debug, Default, Clone, Copy)]
pub struct FxBuildHasher;

impl BuildHasher for FxBuildHasher {
  type Hasher = FxHasher;

  #[inline]
  fn build_hasher(&self) -> Self::Hasher {
    FxHasher::default()
  }
}

/// Compute a 64-bit `FxHash` for a single string key.
#[inline]
fn fx_hash_str(s: &str) -> u64 {
  let mut h = FxHasher::default();
  h.write(s.as_bytes());
  h.write_u8(0xff);
  h.finish()
}

/// Compute a 64-bit `FxHash` for an `(ident, range)` descriptor pair.
#[inline]
fn fx_hash_pair(a: &str, b: &str) -> u64 {
  let mut h = FxHasher::default();
  h.write(a.as_bytes());
  h.write_u8(0xff);
  h.write(b.as_bytes());
  h.write_u8(0xff);
  h.finish()
}

/// Map a 64-bit hash into a power-of-two slot table index.
#[inline]
fn slot_index(hash: u64, mask: usize) -> usize {
  #[allow(clippy::cast_possible_truncation)]
  {
    (hash as usize) & mask
  }
}

/// One slot in the flat span-keyed `by_ident` table.
///
/// `len == 0` marks an empty slot (every indexed key has at least one posting).
#[derive(Clone, Copy)]
struct IdentSlot {
  hash: u64,
  key: Span,
  start: u32,
  len: u32,
}

impl IdentSlot {
  const EMPTY: Self = Self {
    hash: 0,
    key: Span::NONE,
    start: 0,
    len: 0,
  };
}

/// One slot in the flat span-keyed `by_descriptor` table.
///
/// `len == 0` marks an empty slot.
#[derive(Clone, Copy)]
struct DescriptorSlot {
  hash: u64,
  name: Span,
  range: Span,
  start: u32,
  len: u32,
}

impl DescriptorSlot {
  const EMPTY: Self = Self {
    hash: 0,
    name: Span::NONE,
    range: Span::NONE,
    start: 0,
    len: 0,
  };
}

/// Choose a power-of-two open-addressed table size with load factor <= ~0.625.
#[inline]
fn table_capacity(unique_keys: usize) -> usize {
  if unique_keys == 0 {
    return 0;
  }
  let needed = unique_keys.saturating_mul(8) / 5 + 1;
  needed.next_power_of_two().max(8)
}

/// Owned posting index wrapping a [`Lockfile<'static>`] with flat span-keyed
/// open-addressed lookup tables.
///
/// Unlike [`crate::Index`], `OwnedIndex` owns its lockfile (`Send + Sync + 'static`),
/// uses zero `unsafe`, performs zero `String` allocations, and supports opt-in
/// `by_ident` and `by_descriptor` indexing via [`IndexOptions`].
pub struct OwnedIndex {
  lockfile: Lockfile<'static>,
  policy: DuplicatePolicy,
  ident_slots: Vec<IdentSlot>,
  ident_count: usize,
  ident_postings: Vec<EntryId>,
  descriptor_slots: Vec<DescriptorSlot>,
  descriptor_count: usize,
  descriptor_postings: Vec<EntryId>,
}

impl OwnedIndex {
  /// Build an owned posting index from `lockfile`, enforcing `options`.
  ///
  /// On duplicate collision, returns `(Duplicate, lockfile)` so the caller
  /// retains ownership of the parsed lockfile.
  pub(crate) fn build(
    lockfile: Lockfile<'static>,
    options: IndexOptions,
  ) -> Result<Self, (Duplicate, Box<Lockfile<'static>>)> {
    let tables = match build_owned_tables(&lockfile, options) {
      Ok(t) => t,
      Err(dup) => return Err((dup, Box::new(lockfile))),
    };

    Ok(Self {
      lockfile,
      policy: options.duplicate_policy_value(),
      ident_slots: tables.ident_slots,
      ident_count: tables.ident_count,
      ident_postings: tables.ident_postings,
      descriptor_slots: tables.descriptor_slots,
      descriptor_count: tables.descriptor_count,
      descriptor_postings: tables.descriptor_postings,
    })
  }

  /// Borrow the underlying [`Lockfile<'static>`].
  #[inline]
  #[must_use]
  pub const fn lockfile(&self) -> &Lockfile<'static> {
    &self.lockfile
  }

  /// Unwrap the underlying [`Lockfile<'static>`], dropping the index tables.
  #[inline]
  #[must_use]
  pub fn into_lockfile(self) -> Lockfile<'static> {
    self.lockfile
  }

  /// The [`DuplicatePolicy`] enforced when building this index.
  #[inline]
  #[must_use]
  pub const fn policy(&self) -> DuplicatePolicy {
    self.policy
  }

  /// Total number of entries in the lockfile.
  #[inline]
  #[must_use]
  pub fn len(&self) -> usize {
    self.lockfile.len()
  }

  /// Whether the lockfile contains zero entries.
  #[inline]
  #[must_use]
  pub fn is_empty(&self) -> bool {
    self.lockfile.is_empty()
  }

  /// Number of distinct package idents indexed (0 when `by_ident` is disabled).
  #[inline]
  #[must_use]
  pub const fn unique_idents(&self) -> usize {
    self.ident_count
  }

  /// Number of distinct `(ident, range)` descriptors indexed (0 when
  /// `by_descriptor` is disabled).
  #[inline]
  #[must_use]
  pub const fn unique_descriptors(&self) -> usize {
    self.descriptor_count
  }

  /// Look up an entry view by [`EntryId`].
  #[inline]
  #[must_use]
  pub fn entry(&self, id: EntryId) -> Option<EntryView<'_>> {
    self.lockfile.entry(id)
  }

  /// Iterate all entries in file order.
  #[inline]
  #[must_use]
  pub fn entries(&self) -> Entries<'_> {
    self.lockfile.entries()
  }

  /// Candidate [`EntryId`]s whose descriptor list mentions `ident`, in file
  /// order (deduplicated per entry). Returns `&[]` if `by_ident` indexing was
  /// disabled or `ident` is absent.
  #[inline]
  #[must_use]
  pub fn entries_for_ident(&self, ident: &str) -> &[EntryId] {
    if self.ident_slots.is_empty() {
      return &[];
    }
    let text = self.lockfile.text();
    let mask = self.ident_slots.len() - 1;
    let hash = fx_hash_str(ident);
    let mut idx = slot_index(hash, mask);
    loop {
      let slot = self.ident_slots[idx];
      if slot.len == 0 {
        return &[];
      }
      if slot.hash == hash && slot.key.get(text) == ident {
        let start = slot.start as usize;
        let end = start + slot.len as usize;
        return self.ident_postings.get(start..end).unwrap_or(&[]);
      }
      idx = (idx + 1) & mask;
    }
  }

  /// Iterate [`EntryView`]s whose descriptor list mentions `ident`, in file order.
  #[inline]
  pub fn views_for_ident(&self, ident: &str) -> impl Iterator<Item = EntryView<'_>> + '_ {
    self
      .entries_for_ident(ident)
      .iter()
      .filter_map(|&id| self.lockfile.entry(id))
  }

  /// Entries matching the exact `(ident, range)` descriptor, in file order.
  /// Returns `&[]` if `by_descriptor` indexing was disabled or the descriptor
  /// is absent.
  #[inline]
  #[must_use]
  pub fn entries_for_descriptor(&self, ident: &str, range: &str) -> &[EntryId] {
    if self.descriptor_slots.is_empty() {
      return &[];
    }
    let text = self.lockfile.text();
    let mask = self.descriptor_slots.len() - 1;
    let hash = fx_hash_pair(ident, range);
    let mut idx = slot_index(hash, mask);
    loop {
      let slot = self.descriptor_slots[idx];
      if slot.len == 0 {
        return &[];
      }
      if slot.hash == hash && slot.name.get(text) == ident && slot.range.get(text) == range {
        let start = slot.start as usize;
        let end = start + slot.len as usize;
        return self.descriptor_postings.get(start..end).unwrap_or(&[]);
      }
      idx = (idx + 1) & mask;
    }
  }

  /// First entry matching the exact `(ident, range)` descriptor, if any.
  #[inline]
  #[must_use]
  pub fn get_descriptor(&self, ident: &str, range: &str) -> Option<EntryId> {
    self.entries_for_descriptor(ident, range).first().copied()
  }

  /// First [`EntryView`] matching the exact `(ident, range)` descriptor, if any.
  #[inline]
  #[must_use]
  pub fn view_for_descriptor(&self, ident: &str, range: &str) -> Option<EntryView<'_>> {
    self
      .get_descriptor(ident, range)
      .and_then(|id| self.lockfile.entry(id))
  }
}

impl fmt::Debug for OwnedIndex {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("OwnedIndex")
      .field("policy", &self.policy)
      .field("entries", &self.lockfile.len())
      .field("unique_idents", &self.ident_count)
      .field("unique_descriptors", &self.descriptor_count)
      .finish_non_exhaustive()
  }
}

struct OwnedTables {
  ident_slots: Vec<IdentSlot>,
  ident_count: usize,
  ident_postings: Vec<EntryId>,
  descriptor_slots: Vec<DescriptorSlot>,
  descriptor_count: usize,
  descriptor_postings: Vec<EntryId>,
}

type FxMap<K, V> = HashMap<K, V, FxBuildHasher>;

struct OwnedCounts<'l> {
  ident_counts: FxMap<&'l str, (Span, usize)>,
  desc_counts: FxMap<(&'l str, &'l str), (Span, Span, usize)>,
  total_ident_postings: usize,
  total_desc_postings: usize,
}

/// Pass 1: validate duplicate policy and count postings per requested key.
fn count_owned_postings<'l>(
  lockfile: &'l Lockfile<'_>,
  options: IndexOptions,
) -> Result<OwnedCounts<'l>, Duplicate> {
  let entry_count = lockfile.len();
  let policy = options.duplicate_policy_value();
  let want_ident = options.indexes_idents();
  let want_desc = options.indexes_descriptors();

  let mut ident_counts: FxMap<&'l str, (Span, usize)> = if want_ident {
    FxMap::with_capacity_and_hasher(entry_count, FxBuildHasher)
  } else {
    FxMap::with_hasher(FxBuildHasher)
  };
  let mut desc_counts: FxMap<(&'l str, &'l str), (Span, Span, usize)> = if want_desc {
    FxMap::with_capacity_and_hasher(entry_count, FxBuildHasher)
  } else {
    FxMap::with_hasher(FxBuildHasher)
  };
  let mut seen_groups: FxMap<GroupKey<'l>, (EntryId, Option<SourceSpan>)> =
    if policy == DuplicatePolicy::RejectOrderedGroup {
      FxMap::with_capacity_and_hasher(entry_count, FxBuildHasher)
    } else {
      FxMap::with_hasher(FxBuildHasher)
    };
  let mut seen_descs: FxMap<(&'l str, &'l str), (EntryId, Option<SourceSpan>)> =
    if policy == DuplicatePolicy::RejectDescriptor {
      FxMap::with_capacity_and_hasher(entry_count, FxBuildHasher)
    } else {
      FxMap::with_hasher(FxBuildHasher)
    };

  let mut total_ident_postings = 0usize;
  let mut total_desc_postings = 0usize;
  let mut entry_idents: Vec<&'l str> = Vec::with_capacity(4);
  let mut entry_descs: Vec<(&'l str, &'l str)> = Vec::with_capacity(4);

  for entry in lockfile.entries() {
    let id = entry.id();
    let span = entry.source_span();
    let (rows, text) = entry.descriptor_rows();

    if policy == DuplicatePolicy::RejectOrderedGroup {
      let key = GroupKey { rows, text };
      if let Some(&(first, first_span)) = seen_groups.get(&key) {
        return Err(Duplicate {
          policy,
          first,
          duplicate: id,
          first_span,
          duplicate_span: span,
        });
      }
      seen_groups.insert(key, (id, span));
    }

    if !want_ident && !want_desc && policy != DuplicatePolicy::RejectDescriptor {
      continue;
    }

    entry_idents.clear();
    entry_descs.clear();
    for row in rows {
      let name = row.name.get(text);
      let range = row.range.get(text);

      if policy == DuplicatePolicy::RejectDescriptor {
        if let Some(&(first, first_span)) = seen_descs.get(&(name, range)) {
          return Err(Duplicate {
            policy,
            first,
            duplicate: id,
            first_span,
            duplicate_span: span,
          });
        }
        seen_descs.insert((name, range), (id, span));
      }

      if want_desc && !entry_descs.contains(&(name, range)) {
        entry_descs.push((name, range));
        desc_counts
          .entry((name, range))
          .and_modify(|e| e.2 += 1)
          .or_insert((row.name, row.range, 1));
        total_desc_postings += 1;
      }

      if want_ident && !entry_idents.contains(&name) {
        entry_idents.push(name);
        ident_counts
          .entry(name)
          .and_modify(|e| e.1 += 1)
          .or_insert((row.name, 1));
        total_ident_postings += 1;
      }
    }
  }

  Ok(OwnedCounts {
    ident_counts,
    desc_counts,
    total_ident_postings,
    total_desc_postings,
  })
}

/// Lay out the open-addressed `by_ident` slot table and write cursors.
fn build_ident_slots(
  ident_counts: FxMap<&str, (Span, usize)>,
) -> (Vec<IdentSlot>, FxMap<&str, usize>) {
  let count = ident_counts.len();
  let mut slots = vec![IdentSlot::EMPTY; table_capacity(count)];
  let mut cursor = if count > 0 {
    FxMap::with_capacity_and_hasher(count, FxBuildHasher)
  } else {
    FxMap::with_hasher(FxBuildHasher)
  };
  if slots.is_empty() {
    return (slots, cursor);
  }
  let mask = slots.len() - 1;
  let mut offset = 0usize;
  for (name, (name_span, postings)) in ident_counts {
    let hash = fx_hash_str(name);
    let mut idx = slot_index(hash, mask);
    while slots[idx].len != 0 {
      idx = (idx + 1) & mask;
    }
    slots[idx] = IdentSlot {
      hash,
      key: name_span,
      start: u32::try_from(offset).unwrap_or(u32::MAX),
      len: u32::try_from(postings).unwrap_or(u32::MAX),
    };
    cursor.insert(name, offset);
    offset += postings;
  }
  (slots, cursor)
}

/// Lay out the open-addressed `by_descriptor` slot table and write cursors.
fn build_descriptor_slots<'l>(
  desc_counts: FxMap<(&'l str, &'l str), (Span, Span, usize)>,
) -> (Vec<DescriptorSlot>, FxMap<(&'l str, &'l str), usize>) {
  let count = desc_counts.len();
  let mut slots = vec![DescriptorSlot::EMPTY; table_capacity(count)];
  let mut cursor = if count > 0 {
    FxMap::with_capacity_and_hasher(count, FxBuildHasher)
  } else {
    FxMap::with_hasher(FxBuildHasher)
  };
  if slots.is_empty() {
    return (slots, cursor);
  }
  let mask = slots.len() - 1;
  let mut offset = 0usize;
  for ((name, range), (name_span, range_span, postings)) in desc_counts {
    let hash = fx_hash_pair(name, range);
    let mut idx = slot_index(hash, mask);
    while slots[idx].len != 0 {
      idx = (idx + 1) & mask;
    }
    slots[idx] = DescriptorSlot {
      hash,
      name: name_span,
      range: range_span,
      start: u32::try_from(offset).unwrap_or(u32::MAX),
      len: u32::try_from(postings).unwrap_or(u32::MAX),
    };
    cursor.insert((name, range), offset);
    offset += postings;
  }
  (slots, cursor)
}

/// Build flat span-keyed tables while borrowing `lockfile` temporarily.
fn build_owned_tables(
  lockfile: &Lockfile<'_>,
  options: IndexOptions,
) -> Result<OwnedTables, Duplicate> {
  let want_ident = options.indexes_idents();
  let want_desc = options.indexes_descriptors();
  let counts = count_owned_postings(lockfile, options)?;

  let ident_count = counts.ident_counts.len();
  let descriptor_count = counts.desc_counts.len();
  let (ident_slots, mut ident_cursor) = build_ident_slots(counts.ident_counts);
  let (descriptor_slots, mut desc_cursor) = build_descriptor_slots(counts.desc_counts);

  // Pass 2: scatter EntryIds into dense posting slices in file order.
  let mut ident_postings = vec![EntryId::ZERO; counts.total_ident_postings];
  let mut descriptor_postings = vec![EntryId::ZERO; counts.total_desc_postings];

  if want_ident || want_desc {
    let mut entry_idents: Vec<&str> = Vec::with_capacity(4);
    let mut entry_descs: Vec<(&str, &str)> = Vec::with_capacity(4);
    for entry in lockfile.entries() {
      let id = entry.id();
      let (rows, text) = entry.descriptor_rows();
      entry_idents.clear();
      entry_descs.clear();
      for row in rows {
        let name = row.name.get(text);
        let range = row.range.get(text);

        if want_desc && !entry_descs.contains(&(name, range)) {
          entry_descs.push((name, range));
          if let Some(pos) = desc_cursor.get_mut(&(name, range)) {
            descriptor_postings[*pos] = id;
            *pos += 1;
          }
        }
        if want_ident && !entry_idents.contains(&name) {
          entry_idents.push(name);
          if let Some(pos) = ident_cursor.get_mut(name) {
            ident_postings[*pos] = id;
            *pos += 1;
          }
        }
      }
    }
  }

  Ok(OwnedTables {
    ident_slots,
    ident_count,
    ident_postings,
    descriptor_slots,
    descriptor_count,
    descriptor_postings,
  })
}
