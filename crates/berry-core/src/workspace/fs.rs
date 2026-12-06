//! Filesystem `package.json` reader relative to a project root.

use super::json::WorkspaceManifestSource;
use crate::graph::WorkspacePath;
use std::borrow::Cow;
use std::fs::File;
use std::io::{self, Read as _};
use std::path::{Component, Path, PathBuf};

/// Read workspace manifests relative to a project root.
///
/// The workspace path is a relative label, not a filesystem sandbox.
/// Validate untrusted lockfiles before using this filesystem adapter.
#[derive(Debug, Clone)]
pub struct FsWorkspaceManifests {
  root: PathBuf,
}

impl FsWorkspaceManifests {
  /// Set the project root used to resolve workspace paths.
  #[must_use]
  pub fn new(root: impl Into<PathBuf>) -> Self {
    Self { root: root.into() }
  }

  /// The configured project root.
  #[must_use]
  pub fn root(&self) -> &Path {
    &self.root
  }
}

/// Reject workspace paths that contain root/prefix components or traverse
/// above the project root via `..`.
fn validate_relative_workspace(workspace: WorkspacePath<'_>) -> io::Result<()> {
  let mut depth = 0usize;
  for component in workspace.as_path().components() {
    match component {
      Component::Normal(_) => depth += 1,
      Component::ParentDir if depth > 0 => depth -= 1,
      Component::CurDir => {}
      Component::ParentDir | Component::RootDir | Component::Prefix(_) => {
        return Err(io::Error::new(
          io::ErrorKind::InvalidInput,
          "workspace path escapes the project root",
        ));
      }
    }
  }
  Ok(())
}

impl WorkspaceManifestSource for FsWorkspaceManifests {
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    self.root.join(workspace.as_path()).join("package.json")
  }

  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    validate_relative_workspace(workspace)?;
    let mut file = File::open(self.manifest_path(workspace))?;
    let mut text = String::with_capacity(2048);
    file.read_to_string(&mut text)?;
    Ok(Cow::Owned(text))
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::WorkspaceEdgesError;
  use crate::options::ParseOptions;
  use crate::workspace::tests::{names, source};
  use std::sync::atomic::{AtomicU64, Ordering};

  struct TempDir(PathBuf);

  impl TempDir {
    fn new() -> Self {
      static NEXT: AtomicU64 = AtomicU64::new(0);
      loop {
        let id = NEXT.fetch_add(1, Ordering::Relaxed);
        let dir = std::env::temp_dir().join(format!("berry-workspace-{}-{id}", std::process::id()));
        match std::fs::create_dir(&dir) {
          Ok(()) => return Self(dir),
          Err(e) if e.kind() == io::ErrorKind::AlreadyExists => {}
          Err(e) => panic!("could not create isolated test directory: {e}"),
        }
      }
    }
  }

  impl Drop for TempDir {
    fn drop(&mut self) {
      std::fs::remove_dir_all(&self.0).expect("remove isolated test directory");
    }
  }

  #[test]
  fn filesystem_adapter_reads_only_an_isolated_test_directory() {
    let temp = TempDir::new();
    let workspace = temp.0.join("packages/app");
    std::fs::create_dir_all(&workspace).unwrap();
    std::fs::write(
      workspace.join("package.json"),
      r#"{"dependencies":{"local":"workspace:packages/local"}}"#,
    )
    .unwrap();
    let adapter = FsWorkspaceManifests::new(temp.0.clone());
    assert_eq!(adapter.root(), temp.0);
    let src = source("");
    let lockfile = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&adapter)
      .unwrap();
    assert_eq!(
      names(&lockfile),
      [("local".into(), "workspace:packages/local".into())]
    );
    let lockfile = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges(&temp.0)
      .unwrap();
    assert_eq!(
      names(&lockfile),
      [("local".into(), "workspace:packages/local".into())]
    );

    std::fs::remove_file(workspace.join("package.json")).unwrap();
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&adapter)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Io { .. }));
    assert_eq!(error.path(), Some(workspace.join("package.json").as_path()));
    assert_eq!(
      adapter
        .read_manifest(WorkspacePath::new("../outside").unwrap())
        .unwrap_err()
        .kind(),
      io::ErrorKind::InvalidInput
    );
  }
}
