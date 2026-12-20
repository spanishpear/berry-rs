use super::VirtualId;
use crate::ident::{Ident, Locator};
use crate::record::{NameRange, Text};
use std::fmt;
use std::iter::FusedIterator;

/// Classification of one dependency override target.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum OverrideTargetKind<'l> {
  /// Empty string `""`: the dependency edge was removed.
  Removed,
  /// `virtual:<id>`: the target is a virtual instance.
  Virtual(VirtualId<'l>),
  /// A package locator of the form `<ident>@<reference>`.
  Locator(Locator<'l>),
  /// A nonempty value that is neither a virtual id nor a locator.
  Raw(&'l str),
}

/// The raw target of a dependency override, including an empty removed target.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct OverrideTarget<'l>(&'l str);

impl<'l> OverrideTarget<'l> {
  /// The target exactly as written, without surrounding lockfile quotes.
  #[inline]
  #[must_use]
  pub const fn as_str(self) -> &'l str {
    self.0
  }

  /// Whether this override removes the dependency edge.
  #[inline]
  #[must_use]
  pub const fn is_removed(self) -> bool {
    self.0.is_empty()
  }

  /// The id after `virtual:`, if it is nonempty and has no second `virtual:` prefix.
  ///
  /// An empty or doubly prefixed suffix is classified as [`OverrideTargetKind::Raw`].
  #[inline]
  #[must_use]
  pub fn as_virtual_id(self) -> Option<VirtualId<'l>> {
    self
      .0
      .strip_prefix("virtual:")
      .filter(|id| !id.is_empty() && !id.starts_with("virtual:"))
      .map(VirtualId)
  }

  /// A full package locator, unless the value starts with `virtual:`.
  ///
  /// Splitting follows [`Locator::from_resolution`], including scoped names.
  #[inline]
  #[must_use]
  pub fn as_locator(self) -> Option<Locator<'l>> {
    (!self.0.starts_with("virtual:"))
      .then(|| Locator::from_resolution(self.0))
      .flatten()
  }

  /// Classify this target without allocating.
  #[inline]
  #[must_use]
  pub fn kind(self) -> OverrideTargetKind<'l> {
    if self.is_removed() {
      OverrideTargetKind::Removed
    } else if let Some(id) = self.as_virtual_id() {
      OverrideTargetKind::Virtual(id)
    } else if let Some(locator) = self.as_locator() {
      OverrideTargetKind::Locator(locator)
    } else {
      OverrideTargetKind::Raw(self.0)
    }
  }
}

impl fmt::Display for OverrideTarget<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.0)
  }
}

impl AsRef<str> for OverrideTarget<'_> {
  fn as_ref(&self) -> &str {
    self.0
  }
}

/// One name and its target in a `dependencyOverrides` or `virtuals` block.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct DependencyOverride<'l> {
  ident: Ident<'l>,
  target: OverrideTarget<'l>,
}

impl<'l> DependencyOverride<'l> {
  /// The overridden dependency's package name.
  #[inline]
  #[must_use]
  pub const fn ident(self) -> Ident<'l> {
    self.ident
  }

  /// The full package name, including any scope.
  #[inline]
  #[must_use]
  pub const fn name(self) -> &'l str {
    self.ident.as_str()
  }

  /// The classified or raw target of this override.
  #[inline]
  #[must_use]
  pub const fn target(self) -> OverrideTarget<'l> {
    self.target
  }

  /// The target exactly as written, without surrounding lockfile quotes.
  #[inline]
  #[must_use]
  pub const fn raw_value(self) -> &'l str {
    self.target.as_str()
  }
}

/// A borrowed list of dependency overrides, including duplicate names.
#[derive(Clone, Copy)]
pub struct Overrides<'l> {
  text: Text<'l>,
  items: &'l [NameRange],
}

impl<'l> Overrides<'l> {
  /// Construct a list from one segment's override rows.
  #[inline]
  pub(crate) fn new(text: Text<'l>, items: &'l [NameRange]) -> Self {
    Self { text, items }
  }

  /// Number of overrides, including duplicates.
  #[inline]
  #[must_use]
  pub const fn len(&self) -> usize {
    self.items.len()
  }

  /// Whether the list contains no overrides.
  #[inline]
  #[must_use]
  pub const fn is_empty(&self) -> bool {
    self.items.is_empty()
  }

  /// Overrides in source order, including duplicates.
  #[inline]
  #[must_use]
  pub fn iter(&self) -> OverrideIter<'l> {
    OverrideIter {
      text: self.text,
      inner: self.items.iter(),
    }
  }

  /// The last target for `name`, or `None` if the name is absent.
  ///
  /// The reverse scan is allocation-free.
  #[inline]
  #[must_use]
  pub fn get(&self, name: impl AsRef<str>) -> Option<OverrideTarget<'l>> {
    let name = name.as_ref();
    self
      .items
      .iter()
      .rev()
      .find(|row| row.name.eq_str(self.text, name))
      .map(|row| OverrideTarget(row.range.get(self.text)))
  }
}

impl fmt::Debug for Overrides<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_list().entries(self.iter()).finish()
  }
}

impl PartialEq for Overrides<'_> {
  fn eq(&self, other: &Self) -> bool {
    self.iter().eq(other.iter())
  }
}

impl Eq for Overrides<'_> {}

impl<'l> IntoIterator for Overrides<'l> {
  type Item = DependencyOverride<'l>;
  type IntoIter = OverrideIter<'l>;

  fn into_iter(self) -> Self::IntoIter {
    self.iter()
  }
}

impl<'l> IntoIterator for &Overrides<'l> {
  type Item = DependencyOverride<'l>;
  type IntoIter = OverrideIter<'l>;

  fn into_iter(self) -> Self::IntoIter {
    self.iter()
  }
}

/// Iterator over a borrowed list of [`DependencyOverride`] values.
#[derive(Clone)]
pub struct OverrideIter<'l> {
  text: Text<'l>,
  inner: std::slice::Iter<'l, NameRange>,
}

impl<'l> OverrideIter<'l> {
  #[inline]
  fn make(text: Text<'l>, row: &NameRange) -> DependencyOverride<'l> {
    DependencyOverride {
      ident: Ident::new(row.name.get(text)),
      target: OverrideTarget(row.range.get(text)),
    }
  }
}

impl<'l> Iterator for OverrideIter<'l> {
  type Item = DependencyOverride<'l>;

  #[inline]
  fn next(&mut self) -> Option<Self::Item> {
    self.inner.next().map(|row| Self::make(self.text, row))
  }

  #[inline]
  fn size_hint(&self) -> (usize, Option<usize>) {
    self.inner.size_hint()
  }

  #[inline]
  fn nth(&mut self, n: usize) -> Option<Self::Item> {
    self.inner.nth(n).map(|row| Self::make(self.text, row))
  }
}

impl DoubleEndedIterator for OverrideIter<'_> {
  #[inline]
  fn next_back(&mut self) -> Option<Self::Item> {
    self.inner.next_back().map(|row| Self::make(self.text, row))
  }
}

impl ExactSizeIterator for OverrideIter<'_> {}
impl FusedIterator for OverrideIter<'_> {}

impl fmt::Debug for OverrideIter<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("OverrideIter")
      .field("remaining", &self.inner.len())
      .finish()
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::record::Span;

  fn row(src: &str, line: &str, occurrence: usize) -> NameRange {
    let start = src.match_indices(line).nth(occurrence).unwrap().0;
    let colon = line.find(':').unwrap();
    NameRange {
      name: Span::new(start, start + colon),
      range: Span::new(start + colon + 1, start + line.len()),
    }
  }

  #[test]
  fn targets_follow_virtual_and_locator_precedence() {
    let removed = OverrideTarget("");
    assert!(removed.is_removed());
    assert_eq!(removed.kind(), OverrideTargetKind::Removed);
    assert_eq!(removed.to_string(), "");
    let virtual_target = OverrideTarget("virtual:peer-1");
    let id = virtual_target.as_virtual_id().unwrap();
    assert_eq!(id.as_str(), "peer-1");
    assert_eq!(id.as_ref(), "peer-1");
    assert_eq!(id.to_string(), "peer-1");
    assert_eq!(virtual_target.kind(), OverrideTargetKind::Virtual(id));
    assert_eq!(
      OverrideTarget("virtual:").kind(),
      OverrideTargetKind::Raw("virtual:")
    );
    assert!(OverrideTarget("virtual:").as_locator().is_none());
    assert_eq!(
      OverrideTarget("virtual:virtual:peer-1").kind(),
      OverrideTargetKind::Raw("virtual:virtual:peer-1")
    );
    let locator = OverrideTarget("@scope/pkg@npm:2");
    assert_eq!(locator.as_locator().unwrap().ident().as_str(), "@scope/pkg");
    assert_eq!(locator.as_locator().unwrap().reference_str(), "npm:2");
    assert_eq!(
      locator.kind(),
      OverrideTargetKind::Locator(locator.as_locator().unwrap())
    );
    assert_eq!(
      OverrideTarget("plain").kind(),
      OverrideTargetKind::Raw("plain")
    );
    assert_eq!(locator.as_ref(), "@scope/pkg@npm:2");
  }

  #[test]
  fn overrides_keep_duplicates_and_iterate_from_both_ends() {
    let src = "alpha:npm:1\n@scope/pkg:@scope/pkg@npm:2\nalpha:virtual:last\nmissing:\n";
    let rows = [
      row(src, "alpha:npm:1", 0),
      row(src, "@scope/pkg:@scope/pkg@npm:2", 0),
      row(src, "alpha:virtual:last", 0),
      row(src, "missing:", 0),
    ];
    let overrides = Overrides::new(Text::new(src, ""), &rows);
    assert_eq!(overrides.len(), 4);
    assert!(!overrides.is_empty());
    assert_eq!(overrides.get("alpha").unwrap().as_str(), "virtual:last");
    assert!(overrides.get("missing").unwrap().is_removed());
    assert!(overrides.get("absent").is_none());
    let mut iter = overrides.iter();
    assert_eq!(iter.len(), 4);
    assert_eq!(iter.next().unwrap().raw_value(), "npm:1");
    assert_eq!(iter.next_back().unwrap().name(), "missing");
    let scoped = iter.next().unwrap();
    assert_eq!(scoped.ident().scope(), Some("@scope"));
    assert_eq!(
      scoped.target().as_locator().unwrap().reference_str(),
      "npm:2"
    );
    assert_eq!(iter.next().unwrap().name(), "alpha");
    assert_eq!(iter.next(), None);
    assert_eq!(iter.next_back(), None);
    assert_eq!(iter.size_hint(), (0, Some(0)));
    assert_eq!((&overrides).into_iter().count(), 4);
    assert_eq!(overrides.into_iter().count(), 4);
    assert!(Overrides::new(Text::new("", ""), &[]).is_empty());
    assert!(format!("{overrides:?}").contains("DependencyOverride"));
    assert!(format!("{:?}", overrides.iter()).contains("remaining"));
  }

  #[test]
  fn overrides_can_borrow_from_the_synthetic_arena() {
    let src = "source text";
    let arena = "synthetic:virtual:peer\n";
    let base = src.len() + 1;
    let rows = [NameRange {
      name: Span::new(base, base + "synthetic".len()),
      range: Span::new(base + "synthetic:".len(), base + arena.len() - 1),
    }];
    let overrides = Overrides::new(Text::new(src, arena), &rows);
    assert_eq!(
      overrides
        .get("synthetic")
        .unwrap()
        .as_virtual_id()
        .unwrap()
        .as_str(),
      "peer"
    );
  }
}
