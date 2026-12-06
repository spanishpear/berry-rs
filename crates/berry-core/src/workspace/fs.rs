//! Filesystem `package.json` reader with scoped `openat(2)` and worker buffer reuse.
//!
//! During [`Lockfile::with_workspace_edges`](crate::Lockfile::with_workspace_edges),
//! [`FsManifestEdges`] opens the project root directory once for that hydration
//! pass on Unix and resolves relative `<workspace>/package.json` paths via
//! `openat(2)` from a stack buffer, avoiding per-workspace `PathBuf` allocations
//! and full root-prefix VFS path walks while never retaining a stale directory
//! descriptor across calls. Worker threads reuse a bounded byte buffer so
//! reading and scanning thousands of manifests allocates no per-file buffers.

use super::json::{WorkspaceManifestSource, extract_workspace_edges};
use super::{WorkspaceEdgeSink, WorkspaceEdgeSource, WorkspaceEdgesError};
use crate::graph::WorkspacePath;
use std::borrow::Cow;
use std::cell::RefCell;
use std::fs::File;
use std::io::{self, Read as _};
use std::path::{Component, Path, PathBuf};

/// Initial per-worker byte capacity reserved for reading `package.json` files.
const INITIAL_MANIFEST_BUF_CAP: usize = 16 * 1024;

/// Maximum per-worker capacity retained across files before shrinking back to
/// [`INITIAL_MANIFEST_BUF_CAP`].
const MAX_RETAINED_MANIFEST_BUF_CAP: usize = 64 * 1024;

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

  /// Validate `workspace` and open `<workspace>/package.json` via `self.root`.
  fn open_manifest_file(&self, workspace: WorkspacePath<'_>) -> io::Result<File> {
    validate_relative_workspace(workspace)?;
    File::open(self.manifest_path(workspace))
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
    let mut file = self.open_manifest_file(workspace)?;
    let mut text = String::with_capacity(2048);
    file.read_to_string(&mut text)?;
    Ok(Cow::Owned(text))
  }
}

/// Single-pass [`WorkspaceEdgeSource`] adapter scoped to one hydration call,
/// combining a transient `O_DIRECTORY` root descriptor on Unix with bounded
/// worker-local manifest byte buffers.
pub(super) struct FsManifestEdges<'a> {
  fs: &'a FsWorkspaceManifests,
  #[cfg(unix)]
  root_dir: std::sync::OnceLock<Option<File>>,
}

impl<'a> FsManifestEdges<'a> {
  /// Wrap `fs` with a lazily opened scoped directory handle on Unix (falling
  /// back to path-based opens if `O_DIRECTORY` fails).
  pub(super) const fn new(fs: &'a FsWorkspaceManifests) -> Self {
    Self {
      fs,
      #[cfg(unix)]
      root_dir: std::sync::OnceLock::new(),
    }
  }

  /// Open `<workspace>/package.json` using the scoped `root_dir` when available.
  fn open_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<File> {
    validate_relative_workspace(workspace)?;
    #[cfg(unix)]
    if let Some(result) = self.try_openat_manifest(workspace) {
      return result;
    }
    File::open(self.fs.manifest_path(workspace))
  }

  /// Read `<workspace>/package.json` into caller-provided `buf` and validate UTF-8.
  fn read_manifest_into<'b>(
    &self,
    workspace: WorkspacePath<'_>,
    buf: &'b mut Vec<u8>,
  ) -> io::Result<&'b str> {
    let mut file = self.open_manifest(workspace)?;
    buf.clear();
    file.read_to_end(buf)?;
    if crate::utf8::validate_in(buf, 0).is_err() {
      return Err(io::Error::new(
        io::ErrorKind::InvalidData,
        "stream did not contain valid UTF-8",
      ));
    }
    // SAFETY: `crate::utf8::validate_in` verified that every byte of `buf` is UTF-8.
    Ok(unsafe { std::str::from_utf8_unchecked(buf.as_slice()) })
  }

  /// Resolve `<workspace>/package.json` relative to `self.root_dir` via `openat(2)`
  /// from a stack-allocated C string, retrying on `EINTR`.
  #[cfg(unix)]
  fn try_openat_manifest(&self, workspace: WorkspacePath<'_>) -> Option<io::Result<File>> {
    use std::os::fd::{AsRawFd as _, FromRawFd as _};

    const SUFFIX: &[u8] = b"/package.json\0";
    const DOT_MANIFEST: &[u8] = b"package.json\0";
    const STACK_CAP: usize = 1024;

    let dir = self
      .root_dir
      .get_or_init(|| {
        use std::os::unix::fs::OpenOptionsExt as _;
        std::fs::OpenOptions::new()
          .read(true)
          .custom_flags(libc::O_DIRECTORY)
          .open(self.fs.root())
          .ok()
      })
      .as_ref()?;
    let rel = workspace.as_str().as_bytes();
    if rel.contains(&0) || rel.len() + SUFFIX.len() > STACK_CAP {
      return None;
    }

    let mut stack = [0u8; STACK_CAP];
    if rel == b"." {
      stack[..DOT_MANIFEST.len()].copy_from_slice(DOT_MANIFEST);
    } else {
      stack[..rel.len()].copy_from_slice(rel);
      stack[rel.len()..rel.len() + SUFFIX.len()].copy_from_slice(SUFFIX);
    }

    loop {
      // SAFETY: `dir.as_raw_fd()` is a live open directory descriptor owned by
      // `self` for the duration of this call, and `stack` begins with a
      // NUL-terminated relative path with no interior NUL bytes.
      let fd = unsafe {
        libc::openat(
          dir.as_raw_fd(),
          stack.as_ptr().cast::<libc::c_char>(),
          libc::O_RDONLY | libc::O_CLOEXEC,
        )
      };
      if fd >= 0 {
        // SAFETY: `openat` returned a fresh non-negative file descriptor now
        // exclusively owned by this `File`.
        return Some(Ok(unsafe { File::from_raw_fd(fd) }));
      }
      let err = io::Error::last_os_error();
      if err.kind() != io::ErrorKind::Interrupted {
        return Some(Err(err));
      }
    }
  }
}

thread_local! {
  static WORKER_MANIFEST_BUF: RefCell<Vec<u8>> =
    RefCell::new(Vec::with_capacity(INITIAL_MANIFEST_BUF_CAP));
}

impl WorkspaceEdgeSource for FsManifestEdges<'_> {
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    self.fs.manifest_path(workspace)
  }

  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError> {
    WORKER_MANIFEST_BUF.with(|cell| {
      let mut fallback = Vec::new();
      let mut guard = cell.try_borrow_mut().ok();
      let buf: &mut Vec<u8> = guard.as_deref_mut().unwrap_or(&mut fallback);
      let result = self
        .read_manifest_into(workspace, buf)
        .map_err(|source| WorkspaceEdgesError::Io {
          path: self.fs.manifest_path(workspace),
          source,
        })
        .and_then(|manifest| {
          extract_workspace_edges(manifest, || self.fs.manifest_path(workspace), sink)
        });
      if buf.capacity() > MAX_RETAINED_MANIFEST_BUF_CAP {
        buf.clear();
        buf.shrink_to(INITIAL_MANIFEST_BUF_CAP);
      }
      result
    })
  }
}

#[cfg(test)]
mod tests {
  use super::*;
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

  #[test]
  fn directory_swap_and_large_manifest_buffer_cap_work_across_calls() {
    let parent = TempDir::new();
    let live = parent.0.join("project");
    let replacement = parent.0.join("project-next");
    let old_out = parent.0.join("project-old");
    std::fs::create_dir_all(live.join("packages/app")).unwrap();
    std::fs::create_dir_all(replacement.join("packages/app")).unwrap();

    let padding = "x".repeat(96 * 1024);
    std::fs::write(
      live.join("packages/app/package.json"),
      format!(r#"{{"description":"{padding}","dependencies":{{"first":"workspace:^"}}}}"#),
    )
    .unwrap();
    std::fs::write(
      replacement.join("packages/app/package.json"),
      r#"{"dependencies":{"second":"workspace:*"}}"#,
    )
    .unwrap();

    let src = source("");
    let first = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges(&live)
      .unwrap();
    assert_eq!(names(&first), [("first".into(), "workspace:^".into())]);
    WORKER_MANIFEST_BUF.with(|cell| {
      assert!(cell.borrow().capacity() <= MAX_RETAINED_MANIFEST_BUF_CAP);
    });

    std::fs::rename(&live, &old_out).unwrap();
    std::fs::rename(&replacement, &live).unwrap();

    let second = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges(&live)
      .unwrap();
    assert_eq!(names(&second), [("second".into(), "workspace:*".into())]);

    let mut invalid_utf8 = vec![b'x'; 96 * 1024];
    invalid_utf8.push(0xFF);
    std::fs::write(live.join("packages/app/package.json"), invalid_utf8).unwrap();
    let err = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_edges(&live)
      .unwrap_err();
    assert!(matches!(err, WorkspaceEdgesError::Io { .. }));
    WORKER_MANIFEST_BUF.with(|cell| {
      assert!(cell.borrow().capacity() <= MAX_RETAINED_MANIFEST_BUF_CAP);
    });
  }
}
