use super::{Overrides, VirtualId};
use crate::scan::{NameRange, Text, VirtualRec};
use std::fmt;
use std::iter::FusedIterator;

/// One virtual instance and its dependency overrides.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct VirtualInstance<'l> {
  id: VirtualId<'l>,
  overrides: Overrides<'l>,
}

impl<'l> VirtualInstance<'l> {
  /// The virtual instance id, without a `virtual:` prefix.
  #[inline]
  #[must_use]
  pub const fn id(self) -> VirtualId<'l> {
    self.id
  }

  /// The virtual instance id as written in the lockfile.
  #[inline]
  #[must_use]
  pub const fn name(self) -> &'l str {
    self.id.as_str()
  }

  /// This instance's dependency overrides in source order.
  #[inline]
  #[must_use]
  pub const fn overrides(self) -> Overrides<'l> {
    self.overrides
  }
}

/// A borrowed list of virtual instances, including duplicate ids.
#[derive(Clone, Copy)]
pub struct Virtuals<'l> {
  text: Text<'l>,
  overrides: &'l [NameRange],
  items: &'l [VirtualRec],
}

impl<'l> Virtuals<'l> {
  /// Construct a list from one segment's virtual and override rows.
  #[inline]
  pub(crate) fn new(text: Text<'l>, overrides: &'l [NameRange], items: &'l [VirtualRec]) -> Self {
    Self {
      text,
      overrides,
      items,
    }
  }

  /// Number of virtual instances, including duplicate ids.
  #[inline]
  #[must_use]
  pub const fn len(&self) -> usize {
    self.items.len()
  }

  /// Whether the list contains no virtual instances.
  #[inline]
  #[must_use]
  pub const fn is_empty(&self) -> bool {
    self.items.is_empty()
  }

  /// Virtual instances in source order, including duplicates.
  #[inline]
  #[must_use]
  pub fn iter(&self) -> VirtualIter<'l> {
    VirtualIter {
      text: self.text,
      overrides: self.overrides,
      inner: self.items.iter(),
    }
  }

  /// The overrides belonging to the last virtual instance with this `id`.
  ///
  /// The reverse scan is allocation-free.
  #[inline]
  #[must_use]
  pub fn get(&self, id: impl AsRef<str>) -> Option<Overrides<'l>> {
    let id = id.as_ref();
    self
      .items
      .iter()
      .rev()
      .find(|row| row.name.get(self.text) == id)
      .map(|row| virtual_overrides(self.text, self.overrides, row))
  }
}

impl fmt::Debug for Virtuals<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_list().entries(self.iter()).finish()
  }
}

impl PartialEq for Virtuals<'_> {
  fn eq(&self, other: &Self) -> bool {
    self.iter().eq(other.iter())
  }
}

impl Eq for Virtuals<'_> {}

impl<'l> IntoIterator for Virtuals<'l> {
  type Item = VirtualInstance<'l>;
  type IntoIter = VirtualIter<'l>;

  fn into_iter(self) -> Self::IntoIter {
    self.iter()
  }
}

impl<'l> IntoIterator for &Virtuals<'l> {
  type Item = VirtualInstance<'l>;
  type IntoIter = VirtualIter<'l>;

  fn into_iter(self) -> Self::IntoIter {
    self.iter()
  }
}

#[inline]
fn virtual_overrides<'l>(
  text: Text<'l>,
  overrides: &'l [NameRange],
  row: &VirtualRec,
) -> Overrides<'l> {
  let (start, end) = row.overrides;
  Overrides::new(
    text,
    overrides.get(start as usize..end as usize).unwrap_or(&[]),
  )
}

/// Iterator over a borrowed list of [`VirtualInstance`] values.
#[derive(Clone)]
pub struct VirtualIter<'l> {
  text: Text<'l>,
  overrides: &'l [NameRange],
  inner: std::slice::Iter<'l, VirtualRec>,
}

impl<'l> VirtualIter<'l> {
  #[inline]
  fn make(text: Text<'l>, overrides: &'l [NameRange], row: &VirtualRec) -> VirtualInstance<'l> {
    VirtualInstance {
      id: VirtualId(row.name.get(text)),
      overrides: virtual_overrides(text, overrides, row),
    }
  }
}

impl<'l> Iterator for VirtualIter<'l> {
  type Item = VirtualInstance<'l>;

  #[inline]
  fn next(&mut self) -> Option<Self::Item> {
    self
      .inner
      .next()
      .map(|row| Self::make(self.text, self.overrides, row))
  }

  #[inline]
  fn size_hint(&self) -> (usize, Option<usize>) {
    self.inner.size_hint()
  }

  #[inline]
  fn nth(&mut self, n: usize) -> Option<Self::Item> {
    self
      .inner
      .nth(n)
      .map(|row| Self::make(self.text, self.overrides, row))
  }
}

impl DoubleEndedIterator for VirtualIter<'_> {
  #[inline]
  fn next_back(&mut self) -> Option<Self::Item> {
    self
      .inner
      .next_back()
      .map(|row| Self::make(self.text, self.overrides, row))
  }
}

impl ExactSizeIterator for VirtualIter<'_> {}
impl FusedIterator for VirtualIter<'_> {}

impl fmt::Debug for VirtualIter<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("VirtualIter")
      .field("remaining", &self.inner.len())
      .finish()
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::scan::Span;

  fn row(src: &str, line: &str, occurrence: usize) -> NameRange {
    let start = src.match_indices(line).nth(occurrence).unwrap().0;
    let colon = line.find(':').unwrap();
    NameRange {
      name: Span::new(start, start + colon),
      range: Span::new(start + colon + 1, start + line.len()),
    }
  }

  fn virtual_rec(src: &str, id: &str, occurrence: usize, range: (u32, u32)) -> VirtualRec {
    let start = src.match_indices(id).nth(occurrence).unwrap().0;
    VirtualRec {
      name: Span::new(start, start + id.len()),
      overrides: range,
    }
  }

  #[test]
  fn virtuals_use_segment_local_override_ranges_and_last_wins() {
    let src = "peer-one\npeer-two\npeer-one\nfirst:npm:1\nsecond:npm:2\n";
    let rows = [row(src, "first:npm:1", 0), row(src, "second:npm:2", 0)];
    let records = [
      virtual_rec(src, "peer-one", 0, (0, 1)),
      virtual_rec(src, "peer-two", 0, (1, 1)),
      virtual_rec(src, "peer-one", 1, (1, 2)),
    ];
    let virtuals = Virtuals::new(Text::new(src, ""), &rows, &records);
    assert_eq!(virtuals.len(), 3);
    assert_eq!(
      virtuals
        .get("peer-one")
        .unwrap()
        .get("second")
        .unwrap()
        .as_str(),
      "npm:2"
    );
    assert!(virtuals.get("peer-one").unwrap().get("first").is_none());
    assert!(virtuals.get("peer-two").unwrap().is_empty());
    assert!(virtuals.get("missing").is_none());
    let mut iter = virtuals.iter();
    assert_eq!(iter.len(), 3);
    assert_eq!(iter.next().unwrap().id().as_str(), "peer-one");
    assert_eq!(iter.next_back().unwrap().name(), "peer-one");
    assert_eq!(iter.next().unwrap().overrides().len(), 0);
    assert!(iter.next().is_none());
    assert!(iter.next_back().is_none());
    assert_eq!((&virtuals).into_iter().count(), 3);
    assert_eq!(virtuals.into_iter().count(), 3);
    assert!(Virtuals::new(Text::new("", ""), &[], &[]).is_empty());
    assert_eq!(virtuals, Virtuals::new(Text::new(src, ""), &rows, &records));
    assert_ne!(
      virtuals,
      Virtuals::new(Text::new(src, ""), &rows, &records[..2])
    );
    assert!(format!("{virtuals:?}").contains("VirtualInstance"));
    assert!(format!("{:?}", virtuals.iter()).contains("remaining"));
  }
}
