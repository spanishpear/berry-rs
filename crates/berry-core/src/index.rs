//! Ordered cross-chunk duplicate checking and borrowed posting indexes.
//!
//! Global duplicate checks require cross-chunk state, so they are fused into
//! the ordered index build ([`Lockfile::index`]) rather than synchronizing a
//! map inside the parallel scanner. A failed index build leaves the [`Lockfile`]
//! intact for diagnostics or fallback.

use crate::lockfile::Lockfile;
use crate::record::{EntryId, NameRange, SourceSpan, Text};
use std::collections::HashMap;
use std::fmt;
use std::hash::{Hash, Hasher};
use std::ops::Range;

/// Policy governing duplicate entry descriptors during [`Lockfile::index`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DuplicatePolicy {
  /// Retain every physical entry even when descriptors or descriptor groups collide.
  KeepAll,
  /// Reject entries whose ordered descriptor lists are identical.
  ///
  /// Distinct groups that merely overlap (e.g. `[a, b]` vs `[b, c]`) or differ
  /// in order (`[a, b]` vs `[b, a]`) are accepted.
  RejectOrderedGroup,
  /// Reject any duplicate `(ident, range)` descriptor anywhere in the lockfile.
  RejectDescriptor,
}

/// Duplicate entry or descriptor collision reported by [`Lockfile::index`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Duplicate {
  /// Policy that rejected this collision.
  pub policy: DuplicatePolicy,
  /// Earlier entry in file order.
  pub first: EntryId,
  /// Colliding later entry (or the same entry for an intra-header duplicate).
  pub duplicate: EntryId,
  /// Physical source span of [`Self::first`], if captured.
  pub first_span: Option<SourceSpan>,
  /// Physical source span of [`Self::duplicate`], if captured.
  pub duplicate_span: Option<SourceSpan>,
}

impl fmt::Display for Duplicate {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let kind = match self.policy {
      DuplicatePolicy::KeepAll => "duplicate",
      DuplicatePolicy::RejectOrderedGroup => "duplicate ordered descriptor group",
      DuplicatePolicy::RejectDescriptor => "duplicate descriptor",
    };
    write!(
      f,
      "{kind}: entry {} duplicates entry {}",
      self.duplicate.as_u32(),
      self.first.as_u32()
    )
  }
}

impl std::error::Error for Duplicate {}

/// Zero-copy hashable key representing an entry's exact ordered descriptor list.
#[derive(Clone, Copy)]
struct GroupKey<'l> {
  rows: &'l [NameRange],
  text: Text<'l>,
}

impl PartialEq for GroupKey<'_> {
  fn eq(&self, other: &Self) -> bool {
    if self.rows.len() != other.rows.len() {
      return false;
    }
    self.rows.iter().zip(other.rows.iter()).all(|(a, b)| {
      let lhs = (a.name.get(self.text), a.range.get(self.text));
      let rhs = (b.name.get(other.text), b.range.get(other.text));
      lhs == rhs
    })
  }
}

impl Eq for GroupKey<'_> {}

impl Hash for GroupKey<'_> {
  fn hash<H: Hasher>(&self, state: &mut H) {
    self.rows.len().hash(state);
    for row in self.rows {
      row.name.get(self.text).hash(state);
      row.range.get(self.text).hash(state);
    }
  }
}

/// Borrowed posting index over a [`Lockfile`], built in file order with
/// optional cross-chunk duplicate rejection.
///
/// Postings are stored in flat contiguous [`EntryId`] arrays preserving file
/// order, with zero `String` allocations.
pub struct Index<'l> {
  policy: DuplicatePolicy,
  entry_count: usize,
  by_ident: HashMap<&'l str, Range<usize>>,
  ident_postings: Vec<EntryId>,
  by_descriptor: HashMap<(&'l str, &'l str), Range<usize>>,
  descriptor_postings: Vec<EntryId>,
}

impl<'l> Index<'l> {
  /// Build an ordered posting index over `lockfile`, enforcing `policy`.
  pub(crate) fn build(
    lockfile: &'l Lockfile<'_>,
    policy: DuplicatePolicy,
  ) -> Result<Self, Duplicate> {
    let entry_count = lockfile.len();
    let mut ident_counts: HashMap<&'l str, usize> = HashMap::with_capacity(entry_count);
    let mut desc_counts: HashMap<(&'l str, &'l str), usize> = HashMap::with_capacity(entry_count);
    let mut seen_groups: HashMap<GroupKey<'l>, (EntryId, Option<SourceSpan>)> =
      if policy == DuplicatePolicy::RejectOrderedGroup {
        HashMap::with_capacity(entry_count)
      } else {
        HashMap::new()
      };
    let mut seen_descs: HashMap<(&'l str, &'l str), (EntryId, Option<SourceSpan>)> =
      if policy == DuplicatePolicy::RejectDescriptor {
        HashMap::with_capacity(entry_count)
      } else {
        HashMap::new()
      };

    let mut total_ident_postings = 0usize;
    let mut total_desc_postings = 0usize;
    let mut entry_idents: Vec<&'l str> = Vec::with_capacity(4);
    let mut entry_descs: Vec<(&'l str, &'l str)> = Vec::with_capacity(4);

    // Pass 1: validate duplicate policy in file order and count postings per key.
    for entry in lockfile.entries() {
      let id = entry.id();
      let span = entry.source_span();

      if policy == DuplicatePolicy::RejectOrderedGroup {
        let (rows, text) = entry.descriptor_rows();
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

      entry_idents.clear();
      entry_descs.clear();
      for desc in entry.descriptors() {
        let name = desc.ident().as_str();
        let range = desc.range();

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

        if !entry_descs.contains(&(name, range)) {
          entry_descs.push((name, range));
          *desc_counts.entry((name, range)).or_insert(0) += 1;
          total_desc_postings += 1;
        }

        if !entry_idents.contains(&name) {
          entry_idents.push(name);
          *ident_counts.entry(name).or_insert(0) += 1;
          total_ident_postings += 1;
        }
      }
    }

    // Prefix sums for flat dense posting arrays.
    let (by_ident, mut ident_cursor) = build_offsets(ident_counts);
    let (by_descriptor, mut desc_cursor) = build_offsets(desc_counts);

    // Pass 2: scatter EntryIds into their dense slices in exact file order.
    let mut ident_postings = vec![EntryId::ZERO; total_ident_postings];
    let mut descriptor_postings = vec![EntryId::ZERO; total_desc_postings];

    for entry in lockfile.entries() {
      let id = entry.id();
      entry_idents.clear();
      entry_descs.clear();
      for desc in entry.descriptors() {
        let name = desc.ident().as_str();
        let range = desc.range();

        if !entry_descs.contains(&(name, range)) {
          entry_descs.push((name, range));
          if let Some(pos) = desc_cursor.get_mut(&(name, range)) {
            descriptor_postings[*pos] = id;
            *pos += 1;
          }
        }
        if !entry_idents.contains(&name) {
          entry_idents.push(name);
          if let Some(pos) = ident_cursor.get_mut(name) {
            ident_postings[*pos] = id;
            *pos += 1;
          }
        }
      }
    }

    Ok(Self {
      policy,
      entry_count,
      by_ident,
      ident_postings,
      by_descriptor,
      descriptor_postings,
    })
  }

  /// The [`DuplicatePolicy`] used to build this index.
  #[inline]
  #[must_use]
  pub const fn policy(&self) -> DuplicatePolicy {
    self.policy
  }

  /// Total number of entries indexed.
  #[inline]
  #[must_use]
  pub const fn len(&self) -> usize {
    self.entry_count
  }

  /// Whether zero entries were indexed.
  #[inline]
  #[must_use]
  pub const fn is_empty(&self) -> bool {
    self.entry_count == 0
  }

  /// Candidate [`EntryId`]s whose descriptor list mentions `ident`, in file order
  /// (deduplicated per entry).
  #[inline]
  #[must_use]
  pub fn entries_for_ident(&self, ident: &str) -> &[EntryId] {
    self
      .by_ident
      .get(ident)
      .and_then(|r| self.ident_postings.get(r.clone()))
      .unwrap_or(&[])
  }

  /// Entries matching the exact `(ident, range)` descriptor, in file order.
  #[inline]
  #[must_use]
  pub fn entries_for_descriptor(&self, ident: &str, range: &str) -> &[EntryId] {
    self
      .by_descriptor
      .get(&(ident, range))
      .and_then(|r| self.descriptor_postings.get(r.clone()))
      .unwrap_or(&[])
  }

  /// First entry matching the exact `(ident, range)` descriptor, if any.
  #[inline]
  #[must_use]
  pub fn get_descriptor(&self, ident: &str, range: &str) -> Option<EntryId> {
    self.entries_for_descriptor(ident, range).first().copied()
  }
}

/// Convert per-key posting counts into dense prefix-sum ranges and write cursors.
fn build_offsets<K: Eq + Hash + Copy>(
  counts: HashMap<K, usize>,
) -> (HashMap<K, Range<usize>>, HashMap<K, usize>) {
  let mut ranges = HashMap::with_capacity(counts.len());
  let mut cursors = HashMap::with_capacity(counts.len());
  let mut offset = 0usize;
  for (key, count) in counts {
    ranges.insert(key, offset..offset + count);
    cursors.insert(key, offset);
    offset += count;
  }
  (ranges, cursors)
}

impl fmt::Debug for Index<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Index")
      .field("policy", &self.policy)
      .field("entries", &self.entry_count)
      .field("unique_idents", &self.by_ident.len())
      .field("unique_descriptors", &self.by_descriptor.len())
      .finish_non_exhaustive()
  }
}
