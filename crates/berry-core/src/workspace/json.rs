//! `package.json` dependency extraction for compact workspace edges.
//!
//! Extracts workspace dependencies from `"dependencies"`,
//! `"optionalDependencies"`, and `"devDependencies"` in Yarn Berry's canonical
//! precedence order while preserving RFC-8259 duplicate-key semantics.

use super::{WorkspaceEdgeSink, WorkspaceEdgeSource, WorkspaceEdgesError};
use crate::graph::WorkspacePath;
use crate::record::RowIdx;
use serde::de::{Deserializer, IgnoredAny, MapAccess, Visitor};
use serde_json::value::RawValue;
use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap};
use std::fmt;
use std::hash::BuildHasher;
use std::io;
use std::path::PathBuf;

/// Supplies the raw `package.json` text of a workspace.
///
/// Implementations must be safe to call concurrently. Parsing and precedence
/// of dependency fields are handled by the library.
pub trait WorkspaceManifestSource: Sync {
  /// Path to report in I/O, JSON, or conflict errors.
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    workspace.as_path().join("package.json")
  }

  /// Read one manifest; borrowed text need only live for this call.
  ///
  /// # Errors
  ///
  /// Return an [`io::Error`] if the manifest cannot be read or decoded as UTF-8.
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>>;
}

impl WorkspaceManifestSource for BTreeMap<String, String> {
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self
      .get(workspace.as_str())
      .map(|value| Cow::Borrowed(value.as_str()))
      .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "workspace manifest not found"))
  }
}

impl<S: BuildHasher + Sync> WorkspaceManifestSource for HashMap<String, String, S> {
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self
      .get(workspace.as_str())
      .map(|value| Cow::Borrowed(value.as_str()))
      .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "workspace manifest not found"))
  }
}

impl WorkspaceManifestSource for BTreeMap<&str, &str> {
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self
      .get(workspace.as_str())
      .map(|value| Cow::Borrowed(*value))
      .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "workspace manifest not found"))
  }
}

impl<F> WorkspaceManifestSource for F
where
  F: for<'a> Fn(WorkspacePath<'a>) -> io::Result<String> + Sync,
{
  fn read_manifest(&self, workspace: WorkspacePath<'_>) -> io::Result<Cow<'_, str>> {
    self(workspace).map(Cow::Owned)
  }
}

/// Adapts any [`WorkspaceManifestSource`] into a [`WorkspaceEdgeSource`].
pub(super) struct ManifestEdges<'m, M: ?Sized>(pub(super) &'m M);

impl<M: WorkspaceManifestSource + ?Sized> WorkspaceEdgeSource for ManifestEdges<'_, M> {
  fn manifest_path(&self, workspace: WorkspacePath<'_>) -> PathBuf {
    self.0.manifest_path(workspace)
  }

  fn collect_workspace_edges(
    &self,
    workspace: WorkspacePath<'_>,
    sink: &mut WorkspaceEdgeSink<'_>,
  ) -> Result<(), WorkspaceEdgesError> {
    let manifest = self
      .0
      .read_manifest(workspace)
      .map_err(|source| WorkspaceEdgesError::Io {
        path: self.manifest_path(workspace),
        source,
      })?;
    extract_workspace_edges(&manifest, || self.manifest_path(workspace), sink)
  }
}

/// Extract workspace dependency edges from `manifest` in Yarn Berry field
/// precedence order (`dependencies`, `optionalDependencies`, `devDependencies`).
pub(super) fn extract_workspace_edges(
  manifest: &str,
  path: impl Fn() -> PathBuf,
  sink: &mut WorkspaceEdgeSink<'_>,
) -> Result<(), WorkspaceEdgesError> {
  extract_workspace_edges_serde(manifest, path, sink)
}

/// `serde_json` extractor handling string escape sequences, duplicate keys
/// that overwrite invalid values, and exact diagnostic formatting.
fn extract_workspace_edges_serde(
  manifest: &str,
  path: impl Fn() -> PathBuf,
  sink: &mut WorkspaceEdgeSink<'_>,
) -> Result<(), WorkspaceEdgesError> {
  let malformed = |detail| WorkspaceEdgesError::Manifest {
    path: path(),
    detail,
  };
  let fields: ManifestFields<'_> =
    serde_json::from_str(manifest).map_err(|error| malformed(error.to_string()))?;
  for (field, raw) in [
    ("dependencies", fields.dependencies),
    ("optionalDependencies", fields.optional_dependencies),
    ("devDependencies", fields.dev_dependencies),
  ] {
    let Some(raw) = raw else {
      continue;
    };
    if !raw.get().trim_start().starts_with('{') {
      return Err(malformed(format!("{field} must be an object")));
    }
    let mut rows: DependencyRows<'_> =
      serde_json::from_str(raw.get()).map_err(|error| malformed(error.to_string()))?;
    // JSON objects keep only the final value of a duplicate key. Check types
    // only after deduplication, so overwritten malformed values do not fail.
    rows.0.sort_unstable_by(|left, right| {
      left
        .name
        .0
        .cmp(&right.name.0)
        .then_with(|| right.order.cmp(&left.order))
    });
    rows.0.dedup_by(|left, right| left.name.0 == right.name.0);
    for row in rows.0 {
      let range: JsonStr<'_> = serde_json::from_str(row.raw.get())
        .map_err(|_| malformed(format!("{field}.{} must be a string", row.name.0)))?;
      sink.push(&row.name.0, &range.0);
    }
  }
  Ok(())
}

/// Borrowed-when-unescaped JSON string wrapper for `serde_json` deserialization.
struct JsonStr<'de>(Cow<'de, str>);

impl<'de> serde::Deserialize<'de> for JsonStr<'de> {
  fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct StrVisitor;

    impl<'de> Visitor<'de> for StrVisitor {
      type Value = JsonStr<'de>;

      fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a string")
      }

      fn visit_borrowed_str<E: serde::de::Error>(self, value: &'de str) -> Result<Self::Value, E> {
        Ok(JsonStr(Cow::Borrowed(value)))
      }

      fn visit_str<E: serde::de::Error>(self, value: &str) -> Result<Self::Value, E> {
        Ok(JsonStr(Cow::Owned(value.to_owned())))
      }

      fn visit_string<E: serde::de::Error>(self, value: String) -> Result<Self::Value, E> {
        Ok(JsonStr(Cow::Owned(value)))
      }
    }

    deserializer.deserialize_str(StrVisitor)
  }
}

/// Unparsed dependency key/value entry paired with its source arrival order.
struct RawDepRow<'de> {
  name: JsonStr<'de>,
  raw: &'de RawValue,
  order: RowIdx,
}

/// Sequence of raw dependency object entries prior to last-wins deduplication.
struct DependencyRows<'de>(Vec<RawDepRow<'de>>);

impl<'de> serde::Deserialize<'de> for DependencyRows<'de> {
  fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct RowsVisitor;

    impl<'de> Visitor<'de> for RowsVisitor {
      type Value = DependencyRows<'de>;

      fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a dependency object")
      }

      fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
        let mut rows = Vec::with_capacity(map.size_hint().unwrap_or(16));
        while let Some(name) = map.next_key::<JsonStr<'de>>()? {
          let order = RowIdx::from_usize(rows.len());
          rows.push(RawDepRow {
            name,
            raw: map.next_value::<&'de RawValue>()?,
            order,
          });
        }
        Ok(DependencyRows(rows))
      }
    }

    deserializer.deserialize_map(RowsVisitor)
  }
}

/// Top-level `package.json` dependency tables captured as borrowed [`RawValue`]s.
#[derive(Default)]
struct ManifestFields<'de> {
  dependencies: Option<&'de RawValue>,
  optional_dependencies: Option<&'de RawValue>,
  dev_dependencies: Option<&'de RawValue>,
}

impl<'de> serde::Deserialize<'de> for ManifestFields<'de> {
  fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct FieldsVisitor;

    impl<'de> Visitor<'de> for FieldsVisitor {
      type Value = ManifestFields<'de>;

      fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a package.json object")
      }

      fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
        let mut fields = ManifestFields::default();
        while let Some(name) = map.next_key::<JsonStr<'de>>()? {
          match name.0.as_ref() {
            "dependencies" => fields.dependencies = Some(map.next_value()?),
            "optionalDependencies" => fields.optional_dependencies = Some(map.next_value()?),
            "devDependencies" => fields.dev_dependencies = Some(map.next_value()?),
            _ => {
              map.next_value::<IgnoredAny>()?;
            }
          }
        }
        Ok(fields)
      }
    }

    deserializer.deserialize_map(FieldsVisitor)
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::options::ParseOptions;
  use crate::workspace::tests::{names, source};
  use std::path::Path;

  #[test]
  fn manifest_field_precedence_and_all_in_memory_adapters() {
    let src = source("");
    let manifest = r#"{
      "dependencies": {"shared": "workspace:^", "kept": "workspace:*", "removed": "workspace:*"},
      "optionalDependencies": {"shared": "workspace:~", "removed": "npm:2"},
      "devDependencies": {"shared": "workspace:.", "dev": "workspace:packages/dev"},
      "peerDependencies": {"peerOnly": "workspace:*"}
    }"#;
    let expected = [
      ("dev".into(), "workspace:packages/dev".into()),
      ("kept".into(), "workspace:*".into()),
      ("shared".into(), "workspace:.".into()),
    ];
    let map = BTreeMap::from([("packages/app".to_owned(), manifest.to_owned())]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&map)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    assert!(
      hydrated
        .entry(0)
        .unwrap()
        .dependencies()
        .get("removed")
        .is_none()
    );
    assert!(
      hydrated
        .entry(0)
        .unwrap()
        .dependencies()
        .get("peerOnly")
        .is_none()
    );

    let hash: HashMap<_, _> = map.into_iter().collect();
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&hash)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    let borrowed = BTreeMap::from([("packages/app", manifest)]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&borrowed)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    let callback = |_: WorkspacePath<'_>| Ok(manifest.to_owned());
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&callback)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
    let trait_object: &dyn WorkspaceManifestSource = &borrowed;
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(trait_object)
      .unwrap();
    assert_eq!(names(&hydrated), expected);
  }

  #[test]
  fn manifest_strings_borrow_when_possible_and_decode_escapes() {
    let src = source("");
    let manifest = r#"{
      "devDependencies": {"shared": "workspace:.", "new": "workspace:\u005e"},
      "dependencies": {"shared": "workspace:^", "renamed": "workspace:*"},
      "dependencies": {"shared": "workspace:~", "escaped\u004eame": "workspace:."},
      "optionalDependencies": {"shared": "npm:1", "renamed": "workspace:~"},
      "ignored": {"nested": ["any", {"value": true, "num": -12.5, "zero": 0, "nil": null, "off": false}]}
    }"#;
    let provider = BTreeMap::from([("packages/app", manifest)]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&provider)
      .unwrap();
    assert_eq!(
      names(&hydrated),
      [
        ("escapedName".into(), "workspace:.".into()),
        ("new".into(), "workspace:^".into()),
        ("renamed".into(), "workspace:~".into()),
        ("shared".into(), "workspace:.".into()),
      ]
    );
  }

  #[test]
  fn overwritten_invalid_manifest_values_match_json_object_semantics() {
    let src = source("");
    let provider = BTreeMap::from([(
      "packages/app",
      r#"{"dependencies":null,"dependencies":{"kept":false,"kept":"workspace:^"}}"#,
    )]);
    let hydrated = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&provider)
      .unwrap();
    assert_eq!(names(&hydrated), [("kept".into(), "workspace:^".into())]);

    let invalid = BTreeMap::from([(
      "packages/app",
      r#"{"dependencies":{"kept":"workspace:^","kept":false}}"#,
    )]);
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&invalid)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Manifest { .. }));
    assert!(
      error
        .to_string()
        .contains("dependencies.kept must be a string")
    );
  }

  #[test]
  fn malformed_manifests_and_io_errors_report_the_manifest_path() {
    let src = source("");
    for json in [
      "null",
      "{",
      r#"{"a": 01}"#,
      r#"{"a": 1.} "#,
      r#"{"a": 1} trailing"#,
      r#"{"dependencies":[]}"#,
      r#"{"optionalDependencies":{"bad":42}}"#,
      r#"{"devDependencies":null}"#,
    ] {
      let map = BTreeMap::from([("packages/app", json)]);
      let error = ParseOptions::extended()
        .parse(&src)
        .unwrap()
        .with_workspace_manifests(&map)
        .unwrap_err();
      assert!(
        matches!(error, WorkspaceEdgesError::Manifest { .. }),
        "{json}"
      );
      assert_eq!(error.path(), Some(Path::new("packages/app/package.json")));
    }
    let missing: BTreeMap<&str, &str> = BTreeMap::new();
    let error = ParseOptions::extended()
      .parse(&src)
      .unwrap()
      .with_workspace_manifests(&missing)
      .unwrap_err();
    assert!(matches!(error, WorkspaceEdgesError::Io { .. }));
    assert_eq!(error.path(), Some(Path::new("packages/app/package.json")));
  }
}
