//! Borrowed, allocation-free views of Yarn Berry instance-graph metadata.
//!
//! Lists preserve source order and duplicate keys. Name-based lookups return
//! the last matching item, matching Yarn's map semantics.

mod overrides;
mod virtual_id;
mod virtuals;
mod workspace_path;

pub use overrides::{
  DependencyOverride, OverrideIter, OverrideTarget, OverrideTargetKind, Overrides,
};
pub use virtual_id::VirtualId;
pub use virtuals::{VirtualInstance, VirtualIter, Virtuals};
pub use workspace_path::{WorkspacePath, WorkspacePathError};

// Check auto traits in ordinary builds as well as in the unit-test build.
const _: fn() = || {
  fn assert_send_sync<T: Send + Sync>() {}
  assert_send_sync::<VirtualId<'static>>();
  assert_send_sync::<OverrideTargetKind<'static>>();
  assert_send_sync::<OverrideTarget<'static>>();
  assert_send_sync::<DependencyOverride<'static>>();
  assert_send_sync::<Overrides<'static>>();
  assert_send_sync::<OverrideIter<'static>>();
  assert_send_sync::<VirtualInstance<'static>>();
  assert_send_sync::<Virtuals<'static>>();
  assert_send_sync::<VirtualIter<'static>>();
  assert_send_sync::<WorkspacePath<'static>>();
  assert_send_sync::<WorkspacePathError>();
};
