//! Borrowed views of one lockfile entry and its lists.
//!
//! Every view is `Copy` and borrows the [`Lockfile`](crate::Lockfile): it holds
//! the lockfile text and a reference to the parsed span tables, and slices the
//! text on access. Nothing is allocated, except by
//! [`Dependencies::lookup`] (one sorted `Vec`, for many lookups) and
//! [`Dependencies::last_wins`] on unsorted lists.
//!
//! Lists are in source order and keep duplicate keys as written. berry 0.6
//! stored them in `HashMap`s, where the last occurrence of a key won; `get`
//! (and [`Dependencies::last_wins`]) give that same last-wins result.

use crate::graph::{Overrides, Virtuals};
use crate::ident::{Descriptor, Ident, ResolutionView};
use crate::lockfile::Lockfile;
use crate::pipeline::Segment;
use crate::record::{
  EntryId, EntryRec, ExtrasRec, GraphRec, Language, MetaField, MetaRec, NameRange, PackedMeta,
  RowIdx, SourceSpan, Text,
};
use crate::table::{SegTabs, Slabs};
use std::fmt;
use std::iter::FusedIterator;

/// The type of link to use for a package.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LinkType {
  /// The package manager owns the location (typically things within the cache)
  /// e.g. `PnP` linker may unplug packages
  Hard,

  /// The package manager doesn't own the location (symlinks, workspaces, etc),
  /// so the linkers aren't allowed to do anything with them except use them as
  /// they are.
  Soft,
}

impl TryFrom<&str> for LinkType {
  type Error = ();

  fn try_from(s: &str) -> Result<Self, Self::Error> {
    match s {
      "hard" => Ok(Self::Hard),
      "soft" => Ok(Self::Soft),
      _ => Err(()),
    }
  }
}

/// One `dependenciesMeta` value
/// ([Manifest.ts](https://github.com/yarnpkg/berry/blob/master/packages/yarnpkg-core/sources/Manifest.ts#L19)).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct DependencyMeta {
  /// Whether build scripts are enabled for this dependency.
  pub built: Option<bool>,
  /// Whether installation failure is non-fatal for this dependency.
  pub optional: Option<bool>,
  /// Whether `PnP` unplugs this package onto disk.
  pub unplugged: Option<bool>,
}

/// One `peerDependenciesMeta` value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PeerDependencyMeta {
  /// Whether the peer dependency is optional.
  pub optional: bool,
}

#[inline]
fn dependency_meta(m: PackedMeta) -> DependencyMeta {
  DependencyMeta {
    built: m.get(MetaField::Built),
    optional: m.get(MetaField::Optional),
    unplugged: m.get(MetaField::Unplugged),
  }
}

#[inline]
fn peer_dependency_meta(m: PackedMeta) -> PeerDependencyMeta {
  PeerDependencyMeta {
    optional: m.get(MetaField::Optional) == Some(true),
  }
}

/// One entry of a [`Lockfile`](crate::Lockfile): its descriptors (the key
/// line) and its package fields.
#[derive(Clone, Copy)]
pub struct EntryView<'l> {
  lf: &'l Lockfile<'l>,
  seg: &'l Segment,
  rec: &'l EntryRec,
  id: EntryId,
  local: RowIdx,
}

const _: () = assert!(size_of::<EntryView<'_>>() <= 32);

impl<'l> EntryView<'l> {
  #[inline]
  pub(crate) const fn new(
    lf: &'l Lockfile<'l>,
    seg: &'l Segment,
    rec: &'l EntryRec,
    id: EntryId,
    local: RowIdx,
  ) -> Self {
    Self {
      lf,
      seg,
      rec,
      id,
      local,
    }
  }

  #[inline]
  fn src(&self) -> Text<'l> {
    self.lf.text()
  }

  #[inline]
  const fn slabs(&self) -> &'l Slabs {
    &self.lf.slabs
  }

  #[inline]
  const fn tabs(&self) -> &'l SegTabs {
    &self.seg.tabs
  }

  /// Snapshot-scoped zero-based [`EntryId`] of this entry in file order.
  #[inline]
  #[must_use]
  pub const fn id(self) -> EntryId {
    self.id
  }

  /// Physical byte span of this entry in the original lockfile source, if
  /// parsed with [`ParseOptions::source_spans(true)`](crate::ParseOptions::source_spans).
  ///
  /// Looked up on demand so `NoCapture` iteration pays zero per-entry overhead.
  /// Never addresses synthetic arena text.
  #[inline]
  #[must_use]
  pub fn source_span(self) -> Option<SourceSpan> {
    self
      .lf
      .span_for_segment_row(self.seg, self.local.as_usize())
  }

  /// Exact raw source bytes of this entry in the original lockfile source, if
  /// parsed with [`ParseOptions::source_spans(true)`](crate::ParseOptions::source_spans).
  ///
  /// Never includes synthetic resolution or hydrated workspace text.
  #[inline]
  #[must_use]
  pub fn raw_bytes(self) -> Option<&'l [u8]> {
    self.source_span()?.slice_bytes(self.lf.source().as_bytes())
  }

  /// The entry's descriptors (the comma-separated key line), in order.
  #[inline]
  #[must_use]
  pub fn descriptors(&self) -> Descriptors<'l> {
    Descriptors {
      src: self.src(),
      items: self.rec.descs.slice(self.slabs().descs(self.tabs())),
    }
  }

  /// Borrow this entry's raw descriptor row slice for zero-copy indexing.
  #[inline]
  pub(crate) fn descriptor_rows(&self) -> (&'l [NameRange], Text<'l>) {
    (
      self.rec.descs.slice(self.slabs().descs(self.tabs())),
      self.src(),
    )
  }

  /// Borrow this entry's cold [`ExtrasRec`], when present.
  #[inline]
  fn extras(&self) -> Option<&ExtrasRec> {
    self.rec.extras.get(self.slabs().extras(self.tabs()))
  }

  /// Resolve this entry's [`GraphRec`], defaulting to [`GraphRec::EMPTY`].
  #[inline]
  fn graph(&self) -> GraphRec {
    self.extras().map_or(GraphRec::EMPTY, |extras| {
      extras.graph.get(self.slabs().graphs(self.tabs()))
    })
  }

  /// Original descriptors from the embedded instance graph, in source order.
  #[inline]
  #[must_use]
  pub fn original_descriptors(&self) -> Descriptors<'l> {
    Descriptors {
      src: self.src(),
      items: self
        .graph()
        .original_descriptors
        .slice(self.slabs().odescs(self.tabs())),
    }
  }

  /// Dependency override targets in the embedded instance graph.
  #[inline]
  #[must_use]
  pub fn dependency_overrides(&self) -> Overrides<'l> {
    Overrides::new(
      self.src(),
      self
        .graph()
        .overrides
        .slice(self.slabs().overrides(self.tabs())),
    )
  }

  /// Virtual instances and their dependency overrides.
  #[inline]
  #[must_use]
  pub fn virtuals(&self) -> Virtuals<'l> {
    Virtuals::new(
      self.src(),
      self.slabs().overrides(self.tabs()),
      self.graph().virtuals.slice(self.slabs().virts(self.tabs())),
    )
  }

  /// `version`, quotes stripped.
  #[inline]
  #[must_use]
  pub fn version(&self) -> Option<&'l str> {
    self.rec.version.opt(self.src())
  }

  /// `resolution`, quotes stripped, wrapped in a typed [`ResolutionView`].
  #[inline]
  #[must_use]
  pub fn resolution(&self) -> Option<ResolutionView<'l>> {
    self
      .rec
      .resolution
      .opt(self.src())
      .map(|raw| ResolutionView::with_cached_protocol(raw, self.rec.flags.res_proto()))
  }

  /// `languageName` (raw value), `"unknown"` if absent.
  #[inline]
  #[must_use]
  pub fn language_name(&self) -> &'l str {
    match self.rec.flags.language() {
      Language::Unknown => "unknown",
      Language::Node => "node",
      Language::Custom => self
        .extras()
        .and_then(|extras| extras.language.opt(self.src()))
        .unwrap_or("unknown"),
    }
  }

  /// `linkType` (`Hard` if absent).
  #[inline]
  #[must_use]
  pub const fn link_type(&self) -> LinkType {
    if self.rec.flags.is_link_soft() {
      LinkType::Soft
    } else {
      LinkType::Hard
    }
  }

  /// `checksum` (raw value).
  #[inline]
  #[must_use]
  pub fn checksum(&self) -> Option<&'l str> {
    self.rec.checksum.opt(self.src())
  }

  /// `integrity`: the npm `dist.integrity` SRI string of the fetched tarball,
  /// e.g. `sha512-<base64>`, with surrounding quotes stripped (SRI never
  /// contains characters that need escapes). Written by Yarn forks that
  /// record tarball hashes; absent in stock Yarn lockfiles.
  #[inline]
  #[must_use]
  pub fn integrity(&self) -> Option<&'l str> {
    self.rec.integrity.opt(self.src())
  }

  /// `conditions` (raw value).
  #[inline]
  #[must_use]
  pub fn conditions(&self) -> Option<&'l str> {
    self.extras()?.conditions.opt(self.src())
  }

  /// `dependencies` lines, in source order.
  #[inline]
  #[must_use]
  pub fn dependencies(&self) -> Dependencies<'l> {
    Dependencies {
      src: self.src(),
      items: self.rec.deps.slice(self.slabs().deps(self.tabs())),
    }
  }

  /// `peerDependencies` lines, in source order.
  #[inline]
  #[must_use]
  pub fn peer_dependencies(&self) -> Dependencies<'l> {
    let items = self.extras().map_or(&[][..], |extras| {
      extras.peers.slice(self.slabs().peers(self.tabs()))
    });
    Dependencies {
      src: self.src(),
      items,
    }
  }

  /// `bin` lines `(name, path)`, in source order.
  #[inline]
  #[must_use]
  pub fn bin(&self) -> Bins<'l> {
    let items = self.extras().map_or(&[][..], |extras| {
      extras.bins.slice(self.slabs().bins(self.tabs()))
    });
    Bins {
      src: self.src(),
      items,
    }
  }

  /// `dependenciesMeta` items, in source order.
  #[inline]
  #[must_use]
  pub fn dependencies_meta(&self) -> DependenciesMeta<'l> {
    let items = self.extras().map_or(&[][..], |extras| {
      extras.dmeta.slice(self.slabs().dmeta(self.tabs()))
    });
    DependenciesMeta {
      src: self.src(),
      items,
    }
  }

  /// `peerDependenciesMeta` items, in source order.
  #[inline]
  #[must_use]
  pub fn peer_dependencies_meta(&self) -> PeerDependenciesMeta<'l> {
    let items = self.extras().map_or(&[][..], |extras| {
      extras.pmeta.slice(self.slabs().pmeta(self.tabs()))
    });
    PeerDependenciesMeta {
      src: self.src(),
      items,
    }
  }
}

impl fmt::Debug for EntryView<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Entry")
      .field("descriptors", &self.descriptors())
      .field("version", &self.version())
      .field("resolution", &self.resolution())
      .field("language_name", &self.language_name())
      .field("link_type", &self.link_type())
      .field("checksum", &self.checksum())
      .field("integrity", &self.integrity())
      .field("conditions", &self.conditions())
      .field("dependencies", &self.dependencies())
      .field("peer_dependencies", &self.peer_dependencies())
      .field("bin", &self.bin())
      .field("dependencies_meta", &self.dependencies_meta())
      .field("peer_dependencies_meta", &self.peer_dependencies_meta())
      .field("original_descriptors", &self.original_descriptors())
      .field("dependency_overrides", &self.dependency_overrides())
      .field("virtuals", &self.virtuals())
      .finish()
  }
}

/// Defines a `Copy` list view over a span table plus its iterator.
macro_rules! list_view {
  (
    $(#[$doc:meta])* $name:ident, $iter:ident, $rec:ty, $item:ty,
    |$src:ident, $r:ident| $make:expr
  ) => {
    $(#[$doc])*
    #[derive(Clone, Copy)]
    pub struct $name<'l> {
      src: Text<'l>,
      items: &'l [$rec],
    }

    impl<'l> $name<'l> {
      /// Number of items (duplicates included).
      #[inline]
      #[must_use]
      pub const fn len(&self) -> usize {
        self.items.len()
      }

      /// `true` if there are no items.
      #[inline]
      #[must_use]
      pub const fn is_empty(&self) -> bool {
        self.items.is_empty()
      }

      /// The items in source order.
      #[inline]
      #[must_use]
      pub fn iter(&self) -> $iter<'l> {
        $iter {
          src: self.src,
          inner: self.items.iter(),
        }
      }

      #[inline]
      #[allow(clippy::redundant_closure_call)]
      fn make($src: Text<'l>, $r: &'l $rec) -> $item {
        $make
      }
    }

    impl<'l> IntoIterator for $name<'l> {
      type Item = $item;
      type IntoIter = $iter<'l>;
      #[inline]
      fn into_iter(self) -> $iter<'l> {
        self.iter()
      }
    }

    impl<'l> IntoIterator for &$name<'l> {
      type Item = $item;
      type IntoIter = $iter<'l>;
      #[inline]
      fn into_iter(self) -> $iter<'l> {
        self.iter()
      }
    }

    impl fmt::Debug for $name<'_> {
      fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_list().entries(self.iter()).finish()
      }
    }

    #[doc = concat!("Iterator over a [`", stringify!($name), "`].")]
    #[derive(Clone)]
    pub struct $iter<'l> {
      src: Text<'l>,
      inner: std::slice::Iter<'l, $rec>,
    }

    impl<'l> Iterator for $iter<'l> {
      type Item = $item;
      #[inline]
      fn next(&mut self) -> Option<$item> {
        let src = self.src;
        self.inner.next().map(|r| $name::make(src, r))
      }
      #[inline]
      fn size_hint(&self) -> (usize, Option<usize>) {
        self.inner.size_hint()
      }
      #[inline]
      fn nth(&mut self, n: usize) -> Option<$item> {
        let src = self.src;
        self.inner.nth(n).map(|r| $name::make(src, r))
      }
    }

    impl DoubleEndedIterator for $iter<'_> {
      #[inline]
      fn next_back(&mut self) -> Option<Self::Item> {
        let src = self.src;
        self.inner.next_back().map(|r| $name::make(src, r))
      }
    }

    impl ExactSizeIterator for $iter<'_> {}
    impl FusedIterator for $iter<'_> {}

    impl fmt::Debug for $iter<'_> {
      fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct(stringify!($iter))
          .field("remaining", &self.inner.len())
          .finish()
      }
    }
  };
}

list_view!(
  /// An entry's descriptors ([`EntryView::descriptors`]).
  Descriptors,
  DescriptorIter,
  NameRange,
  Descriptor<'l>,
  |src, d| d.descriptor(src)
);

list_view!(
  /// `dependencies` or `peerDependencies` lines ([`EntryView::dependencies`]),
  /// in source order, each as a [`Descriptor`] (`ident()` is the key,
  /// `range()` the value).
  Dependencies,
  DependencyIter,
  NameRange,
  Descriptor<'l>,
  |src, d| d.descriptor(src)
);

list_view!(
  /// `bin` lines `(name, path)` ([`EntryView::bin`]), in source order.
  Bins,
  BinIter,
  NameRange,
  (&'l str, &'l str),
  |src, b| (b.name.get(src), b.range.get(src))
);

list_view!(
  /// `dependenciesMeta` items ([`EntryView::dependencies_meta`]), in source
  /// order.
  DependenciesMeta,
  DependencyMetaIter,
  MetaRec,
  (Ident<'l>, DependencyMeta),
  |src, m| (Ident::new(m.name.get(src)), dependency_meta(m.meta))
);

list_view!(
  /// `peerDependenciesMeta` items ([`EntryView::peer_dependencies_meta`]),
  /// in source order.
  PeerDependenciesMeta,
  PeerDependencyMetaIter,
  MetaRec,
  (Ident<'l>, PeerDependencyMeta),
  |src, m| (Ident::new(m.name.get(src)), peer_dependency_meta(m.meta))
);

impl<'l> Descriptors<'l> {
  /// Descriptor `i`.
  #[inline]
  #[must_use]
  pub fn get(&self, i: usize) -> Option<Descriptor<'l>> {
    self.items.get(i).map(|d| d.descriptor(self.src))
  }

  /// The first descriptor (every parsed entry has at least one).
  #[inline]
  #[must_use]
  pub fn first(&self) -> Option<Descriptor<'l>> {
    self.get(0)
  }
}

impl<'l> Dependencies<'l> {
  #[inline]
  fn name(&self, d: &NameRange) -> &'l str {
    d.name.get(self.src)
  }

  /// The dependency named `name` (`"pkg"` or `"@scope/pkg"`); the last one if
  /// the name is listed more than once, as in berry 0.6's map.
  ///
  /// A reverse linear scan without allocation (entries have ~12 dependencies
  /// on average). For many lookups on one long list use
  /// [`lookup`](Self::lookup).
  #[inline]
  #[must_use]
  pub fn get(&self, name: &str) -> Option<Descriptor<'l>> {
    self
      .items
      .iter()
      .rev()
      .find(|d| d.name.eq_str(self.src, name))
      .map(|d| d.descriptor(self.src))
  }

  /// Each name once, with its last value (exactly the items berry 0.6 kept in
  /// its `HashMap`), in source order of those last occurrences.
  ///
  /// Allocation-free when the names are strictly sorted, as Yarn writes
  /// them; an unsorted list costs one allocation and O(n log n).
  #[must_use]
  pub fn last_wins(&self) -> LastWins<'l> {
    LastWins::new(*self)
  }

  /// A by-name lookup table for many [`get`](DependencyLookup::get)s: built
  /// in O(n log n) with one allocation, then O(log n) per lookup, with the
  /// same results as [`get`](Self::get).
  #[must_use]
  pub fn lookup(&self) -> DependencyLookup<'l> {
    DependencyLookup::new(*self)
  }
}

impl<'l> Bins<'l> {
  /// The path of the binary `name` (last occurrence).
  #[inline]
  #[must_use]
  pub fn get(&self, name: &str) -> Option<&'l str> {
    self
      .items
      .iter()
      .rev()
      .find(|b| b.name.eq_str(self.src, name))
      .map(|b| b.range.get(self.src))
  }
}

impl DependenciesMeta<'_> {
  /// The metadata of the dependency `name` (last occurrence).
  #[inline]
  #[must_use]
  pub fn get(&self, name: &str) -> Option<DependencyMeta> {
    self
      .items
      .iter()
      .rev()
      .find(|m| m.name.eq_str(self.src, name))
      .map(|m| dependency_meta(m.meta))
  }
}

impl PeerDependenciesMeta<'_> {
  /// The metadata of the peer dependency `name` (last occurrence).
  #[inline]
  #[must_use]
  pub fn get(&self, name: &str) -> Option<PeerDependencyMeta> {
    self
      .items
      .iter()
      .rev()
      .find(|m| m.name.eq_str(self.src, name))
      .map(|m| peer_dependency_meta(m.meta))
  }
}

/// Iterator returned by [`Dependencies::last_wins`].
pub struct LastWins<'l> {
  deps: Dependencies<'l>,
  pos: usize,
  /// `None`: strictly sorted, so every item is kept.
  keep: Option<Vec<bool>>,
}

impl<'l> LastWins<'l> {
  fn new(deps: Dependencies<'l>) -> Self {
    let items = deps.items;
    let sorted = items
      .windows(2)
      .all(|w| deps.name(&w[0]) < deps.name(&w[1]));
    let keep = (!sorted).then(|| {
      let mut order: Vec<usize> = (0..items.len()).collect();
      // Same name: later items first, so the first of each run is the last
      // occurrence.
      order.sort_unstable_by(|&a, &b| {
        deps
          .name(&items[a])
          .cmp(deps.name(&items[b]))
          .then(b.cmp(&a))
      });
      let mut flags = vec![false; items.len()];
      let mut prev: Option<&str> = None;
      for i in order {
        let name = deps.name(&items[i]);
        if prev != Some(name) {
          flags[i] = true;
          prev = Some(name);
        }
      }
      flags
    });
    Self { deps, pos: 0, keep }
  }
}

impl<'l> Iterator for LastWins<'l> {
  type Item = Descriptor<'l>;
  fn next(&mut self) -> Option<Descriptor<'l>> {
    while self.pos < self.deps.items.len() {
      let i = self.pos;
      self.pos += 1;
      if self.keep.as_ref().is_none_or(|k| k[i]) {
        return Some(self.deps.items[i].descriptor(self.deps.src));
      }
    }
    None
  }

  fn size_hint(&self) -> (usize, Option<usize>) {
    let rest = self.deps.items.len() - self.pos;
    let min = if self.keep.is_none() {
      rest
    } else {
      usize::from(rest > 0)
    };
    (min, Some(rest))
  }
}

impl FusedIterator for LastWins<'_> {}

impl fmt::Debug for LastWins<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("LastWins")
      .field("remaining", &(self.deps.items.len() - self.pos))
      .finish_non_exhaustive()
  }
}

/// Name-sorted lookup table over one list of dependency lines
/// ([`Dependencies::lookup`]). Holds the last occurrence of each name.
#[derive(Clone)]
pub struct DependencyLookup<'l> {
  src: Text<'l>,
  /// Sorted by name, one line per name (its last occurrence).
  lines: Vec<&'l NameRange>,
}

impl<'l> DependencyLookup<'l> {
  fn new(deps: Dependencies<'l>) -> Self {
    let src = deps.src;
    let mut lines: Vec<&'l NameRange> = deps.items.iter().collect();
    // Same name: later lines (larger start offset) first, so `dedup_by`, which
    // keeps the first of each run, keeps the last occurrence.
    lines.sort_unstable_by(|a, b| {
      a.name
        .get(src)
        .cmp(b.name.get(src))
        .then(b.name.start.cmp(&a.name.start))
    });
    lines.dedup_by(|later, kept| later.name.get(src) == kept.name.get(src));
    Self { src, lines }
  }

  /// The dependency named `name` (last occurrence), in O(log n).
  #[must_use]
  pub fn get(&self, name: &str) -> Option<Descriptor<'l>> {
    self
      .lines
      .binary_search_by(|d| d.name.get(self.src).cmp(name))
      .ok()
      .map(|i| self.lines[i].descriptor(self.src))
  }

  /// Number of distinct names.
  #[must_use]
  pub fn len(&self) -> usize {
    self.lines.len()
  }

  /// `true` if there are no dependencies.
  #[must_use]
  pub fn is_empty(&self) -> bool {
    self.lines.is_empty()
  }

  /// The distinct dependencies, sorted by name (last occurrence of each).
  pub fn iter(&self) -> impl ExactSizeIterator<Item = Descriptor<'l>> + '_ {
    self.lines.iter().map(|d| d.descriptor(self.src))
  }
}

impl fmt::Debug for DependencyLookup<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_list().entries(self.iter()).finish()
  }
}
