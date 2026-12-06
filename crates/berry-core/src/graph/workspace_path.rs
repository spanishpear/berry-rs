use std::fmt;
use std::path::Path;

/// A relative path naming a workspace in the lockfile.
///
/// This is a path label, not a sandbox boundary: callers handling untrusted
/// lockfiles must still decide which filesystem paths they will allow.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct WorkspacePath<'l>(&'l str);

impl<'l> WorkspacePath<'l> {
  /// Validate a nonempty relative path without NUL bytes.
  ///
  /// `.` and parent components are accepted: Yarn workspace paths can be
  /// relative to the project root or to another workspace.
  pub fn new(path: &'l str) -> Result<Self, WorkspacePathError> {
    if path.is_empty() || path.contains('\0') || !Path::new(path).is_relative() {
      Err(WorkspacePathError)
    } else {
      Ok(Self(path))
    }
  }

  /// The workspace path as written, without a `workspace:` prefix.
  #[inline]
  #[must_use]
  pub const fn as_str(self) -> &'l str {
    self.0
  }

  /// The workspace path as a platform-native [`Path`].
  #[inline]
  #[must_use]
  pub fn as_path(self) -> &'l Path {
    Path::new(self.0)
  }
}

impl<'l> TryFrom<&'l str> for WorkspacePath<'l> {
  type Error = WorkspacePathError;

  fn try_from(path: &'l str) -> Result<Self, Self::Error> {
    Self::new(path)
  }
}

impl fmt::Display for WorkspacePath<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(self.0)
  }
}

impl AsRef<str> for WorkspacePath<'_> {
  fn as_ref(&self) -> &str {
    self.0
  }
}

impl AsRef<Path> for WorkspacePath<'_> {
  fn as_ref(&self) -> &Path {
    self.as_path()
  }
}

/// An empty, absolute, or NUL-containing workspace path.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct WorkspacePathError;

impl fmt::Display for WorkspacePathError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("workspace path must be a nonempty relative path without NUL bytes")
  }
}

impl std::error::Error for WorkspacePathError {}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn workspace_paths_are_relative_and_borrowed() {
    let path = WorkspacePath::try_from("packages/app").unwrap();
    assert_eq!(path.as_str(), "packages/app");
    assert_eq!(path.as_path(), Path::new("packages/app"));
    assert_eq!(path.to_string(), "packages/app");
    assert_eq!(AsRef::<str>::as_ref(&path), "packages/app");
    assert_eq!(AsRef::<Path>::as_ref(&path), Path::new("packages/app"));
    assert!(WorkspacePath::try_from(".").is_ok());
    assert!(WorkspacePath::try_from("../packages/app").is_ok());
    for bad in ["", "/tmp/app", "packages/\0app"] {
      assert_eq!(WorkspacePath::try_from(bad), Err(WorkspacePathError));
    }
  }
}
