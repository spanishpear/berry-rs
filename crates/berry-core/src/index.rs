//! Ordered cross-chunk duplicate checking and borrowed posting indexes.
//!
//! Global duplicate checks require cross-chunk state, so they are fused into
//! the ordered index build ([`Lockfile::index`]) rather than synchronizing a
//! map inside the parallel scanner. A failed index build leaves the [`Lockfile`]
//! intact for diagnostics or fallback.

mod owned;

pub use owned::OwnedIndex;

use crate::lockfile::Lockfile;
use crate::record::{EntryId, NameRange, SourceSpan, Text};
use owned::FxBuildHasher;
use std::collections::HashMap;
use std::fmt;
use std::hash::{Hash, Hasher};
use std::ops::Range;

/// Options controlling which posting tables and duplicate checks are built by
/// [`Lockfile::index_with`] and [`Lockfile::into_owned_index`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct IndexOptions {
  policy: DuplicatePolicy,
  by_ident: bool,
  by_descriptor: bool,
}

impl IndexOptions {
  /// Default options: [`DuplicatePolicy::KeepAll`] with both `by_ident` and
  /// `by_descriptor` posting tables enabled.
  #[inline]
  #[must_use]
  pub const fn new() -> Self {
    Self {
      policy: DuplicatePolicy::KeepAll,
      by_ident: true,
      by_descriptor: true,
    }
  }

  /// Configure the [`DuplicatePolicy`] enforced while building the index.
  #[inline]
  #[must_use]
  pub const fn duplicate_policy(mut self, policy: DuplicatePolicy) -> Self {
    self.policy = policy;
    self
  }

  /// Enable or disable the `by_ident` posting table.
  #[inline]
  #[must_use]
  pub const fn by_ident(mut self, enabled: bool) -> Self {
    self.by_ident = enabled;
    self
  }

  /// Enable or disable the `by_descriptor` posting table.
  #[inline]
  #[must_use]
  pub const fn by_descriptor(mut self, enabled: bool) -> Self {
    self.by_descriptor = enabled;
    self
  }

  /// Configured [`DuplicatePolicy`].
  #[inline]
  #[must_use]
  pub const fn duplicate_policy_value(self) -> DuplicatePolicy {
    self.policy
  }

  /// Whether the `by_ident` table is enabled.
  #[inline]
  #[must_use]
  pub const fn indexes_idents(self) -> bool {
    self.by_ident
  }

  /// Whether the `by_descriptor` table is enabled.
  #[inline]
  #[must_use]
  pub const fn indexes_descriptors(self) -> bool {
    self.by_descriptor
  }
}

impl Default for IndexOptions {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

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

/// Fast `FxHash`-backed map alias for index construction.
type FxMap<K, V> = HashMap<K, V, FxBuildHasher>;

/// Zero-copy hashable key representing an entry's exact ordered descriptor list.
#[derive(Clone, Copy)]
pub struct GroupKey<'l> {
  pub rows: &'l [NameRange],
  pub text: Text<'l>,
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
  by_ident: HashMap<&'l str, Range<usize>, FxBuildHasher>,
  ident_postings: Vec<EntryId>,
  by_descriptor: HashMap<(&'l str, &'l str), Range<usize>, FxBuildHasher>,
  descriptor_postings: Vec<EntryId>,
}

impl<'l> Index<'l> {
  /// Build an ordered posting index over `lockfile`, enforcing `options`.
  pub(crate) fn build_with(
    lockfile: &'l Lockfile<'_>,
    options: IndexOptions,
  ) -> Result<Self, Duplicate> {
    let entry_count = lockfile.len();
    let policy = options.duplicate_policy_value();
    let want_ident = options.indexes_idents();
    let want_desc = options.indexes_descriptors();

    let mut ident_counts: HashMap<&'l str, usize, FxBuildHasher> = if want_ident {
      HashMap::with_capacity_and_hasher(entry_count, FxBuildHasher)
    } else {
      HashMap::with_hasher(FxBuildHasher)
    };
    let mut desc_counts: HashMap<(&'l str, &'l str), usize, FxBuildHasher> = if want_desc {
      HashMap::with_capacity_and_hasher(entry_count, FxBuildHasher)
    } else {
      HashMap::with_hasher(FxBuildHasher)
    };
    let mut seen_groups: HashMap<GroupKey<'l>, (EntryId, Option<SourceSpan>), FxBuildHasher> =
      if policy == DuplicatePolicy::RejectOrderedGroup {
        HashMap::with_capacity_and_hasher(entry_count, FxBuildHasher)
      } else {
        HashMap::with_hasher(FxBuildHasher)
      };
    let mut seen_descs: HashMap<(&'l str, &'l str), (EntryId, Option<SourceSpan>), FxBuildHasher> =
      if policy == DuplicatePolicy::RejectDescriptor {
        HashMap::with_capacity_and_hasher(entry_count, FxBuildHasher)
      } else {
        HashMap::with_hasher(FxBuildHasher)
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

      if !want_ident && !want_desc && policy != DuplicatePolicy::RejectDescriptor {
        continue;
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

        if want_desc && !entry_descs.contains(&(name, range)) {
          entry_descs.push((name, range));
          *desc_counts.entry((name, range)).or_insert(0) += 1;
          total_desc_postings += 1;
        }

        if want_ident && !entry_idents.contains(&name) {
          entry_idents.push(name);
          *ident_counts.entry(name).or_insert(0) += 1;
          total_ident_postings += 1;
        }
      }
    }

    // Prefix sums for flat dense posting arrays.
    let (by_ident, ident_cursor) = build_offsets(ident_counts);
    let (by_descriptor, desc_cursor) = build_offsets(desc_counts);

    // Pass 2: scatter EntryIds into their dense slices in exact file order.
    let (ident_postings, descriptor_postings) = scatter_borrowed_postings(
      lockfile,
      want_ident,
      want_desc,
      total_ident_postings,
      total_desc_postings,
      ident_cursor,
      desc_cursor,
    );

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

/// Scatter [`EntryId`] postings into their pre-allocated dense arrays in file order.
fn scatter_borrowed_postings<'l>(
  lockfile: &'l Lockfile<'_>,
  want_ident: bool,
  want_desc: bool,
  total_ident_postings: usize,
  total_desc_postings: usize,
  mut ident_cursor: FxMap<&'l str, usize>,
  mut desc_cursor: FxMap<(&'l str, &'l str), usize>,
) -> (Vec<EntryId>, Vec<EntryId>) {
  let mut ident_postings = vec![EntryId::ZERO; total_ident_postings];
  let mut descriptor_postings = vec![EntryId::ZERO; total_desc_postings];
  if !want_ident && !want_desc {
    return (ident_postings, descriptor_postings);
  }

  let mut entry_idents: Vec<&'l str> = Vec::with_capacity(4);
  let mut entry_descs: Vec<(&'l str, &'l str)> = Vec::with_capacity(4);
  for entry in lockfile.entries() {
    let id = entry.id();
    entry_idents.clear();
    entry_descs.clear();
    for desc in entry.descriptors() {
      let name = desc.ident().as_str();
      let range = desc.range();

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
  (ident_postings, descriptor_postings)
}

/// Convert per-key posting counts into dense prefix-sum ranges and write cursors.
fn build_offsets<K: Eq + Hash + Copy>(
  counts: FxMap<K, usize>,
) -> (FxMap<K, Range<usize>>, FxMap<K, usize>) {
  let mut ranges = FxMap::with_capacity_and_hasher(counts.len(), FxBuildHasher);
  let mut cursors = FxMap::with_capacity_and_hasher(counts.len(), FxBuildHasher);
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
