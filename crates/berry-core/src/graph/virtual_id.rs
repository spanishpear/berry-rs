use std::fmt;

/// A virtual instance id (the suffix after `virtual:` in an override target).
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct VirtualId<'l>(pub(super) &'l str);

impl<'l> VirtualId<'l> {
  /// Validate a nonempty virtual identifier without a leading `virtual:` prefix.
  #[inline]
  #[must_use]
  pub fn new(id: &'l str) -> Option<Self> {
    (!id.is_empty() && !id.starts_with("virtual:")).then_some(Self(id))
  }

  /// The identifier without a `virtual:` prefix.
  #[inline]
  #[must_use]
  pub const fn as_str(self) -> &'l str {
    self.0
  }
}

impl fmt::Display for VirtualId<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.0)
  }
}

impl AsRef<str> for VirtualId<'_> {
  fn as_ref(&self) -> &str {
    self.0
  }
}
