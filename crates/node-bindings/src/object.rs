//! Serialize the existing Rust views for one V8 object-materialization pass.

use berry::{Descriptors, EntryView, Ident, LinkType, Lockfile};
use napi::{Error, Result};
use std::borrow::Cow;
use std::collections::HashSet;

pub(crate) trait WriteFields {
  fn string(&mut self, key: &str, value: &str) -> Result<()>;

  fn nested(
    &mut self,
    key: &str,
    map_size: usize,
    write: impl FnOnce(&mut Self) -> Result<()>,
  ) -> Result<()>;

  fn object(&mut self, key: &str, write: impl FnOnce(&mut Self) -> Result<()>) -> Result<()> {
    self.nested(key, 0, write)
  }
}

struct Fields<'a> {
  out: &'a mut Vec<u8>,
  first: bool,
}

fn string(out: &mut Vec<u8>, value: &str) -> Result<()> {
  serde_json::to_writer(out, value).map_err(|err| Error::from_reason(err.to_string()))
}

fn object(out: &mut Vec<u8>, write: impl FnOnce(&mut Fields<'_>) -> Result<()>) -> Result<()> {
  out.push(b'{');
  write(&mut Fields { out, first: true })?;
  out.push(b'}');
  Ok(())
}

impl Fields<'_> {
  fn key(&mut self, key: &str) -> Result<()> {
    if self.first {
      self.first = false;
    } else {
      self.out.push(b',');
    }
    string(self.out, key)?;
    self.out.push(b':');
    Ok(())
  }
}

impl WriteFields for Fields<'_> {
  fn string(&mut self, key: &str, value: &str) -> Result<()> {
    self.key(key)?;
    string(self.out, value)
  }

  fn nested(
    &mut self,
    key: &str,
    _: usize,
    write: impl FnOnce(&mut Self) -> Result<()>,
  ) -> Result<()> {
    self.key(key)?;
    self.out.push(b'{');
    let parent_first = self.first;
    self.first = true;
    write(self)?;
    self.first = parent_first;
    self.out.push(b'}');
    Ok(())
  }
}

fn ident_key(ident: Ident<'_>) -> Cow<'_, str> {
  match ident.scope() {
    Some(_) => Cow::Owned(ident.to_string()),
    None => Cow::Borrowed(ident.name()),
  }
}

fn dependencies<'a>(
  fields: &mut impl WriteFields,
  name: &str,
  items: impl ExactSizeIterator<Item = berry::Descriptor<'a>>,
) -> Result<()> {
  if items.len() != 0 {
    fields.nested(name, items.len(), |fields| {
      for value in items {
        fields.string(&ident_key(value.ident()), value.range())?;
      }
      Ok(())
    })?;
  }
  Ok(())
}

fn descriptor_key(descriptors: Descriptors<'_>) -> Cow<'_, str> {
  let mut items = descriptors.iter();
  if items.len() == 1
    && let Some(raw) = items.next().and_then(|item| item.raw())
  {
    return Cow::Borrowed(raw);
  }
  Cow::Owned(
    descriptors
      .iter()
      .map(|item| {
        item
          .raw()
          .map_or_else(|| Cow::Owned(item.to_string()), Cow::Borrowed)
      })
      .collect::<Vec<_>>()
      .join(", "),
  )
}

// The core supplies defaults for two fields. The existing borrowed spans
// let us distinguish an absent field from an explicit default.
fn entry_offset(source: &str, entry: EntryView<'_>) -> Option<usize> {
  let raw = entry.descriptors().first()?.raw()?;
  (raw.as_ptr() as usize).checked_sub(source.as_ptr() as usize)
}

fn flag(value: bool) -> &'static str {
  if value { "true" } else { "false" }
}

fn package(fields: &mut impl WriteFields, entry: EntryView<'_>, input: Option<&str>) -> Result<()> {
  for (key, value) in [
    ("version", entry.version()),
    ("resolution", entry.resolution()),
    ("checksum", entry.checksum()),
  ] {
    if let Some(value) = value {
      fields.string(key, value)?;
    }
  }
  if let Some(conditions) = entry.conditions() {
    // Unlike other scalar views, the core deliberately exposes raw condition
    // text. Yarn quotes values such as "!os=win32" using JSON string syntax.
    let decoded = conditions
      .starts_with('"')
      .then(|| serde_json::from_str::<String>(conditions).ok())
      .flatten();
    fields.string("conditions", decoded.as_deref().unwrap_or(conditions))?;
  }
  let language = entry.language_name();
  if language != "unknown" || input.is_none_or(|text| text.contains("\n  languageName:")) {
    fields.string("languageName", language)?;
  }
  match entry.link_type() {
    LinkType::Soft => fields.string("linkType", "soft")?,
    LinkType::Hard if input.is_none_or(|text| text.contains("\n  linkType:")) => {
      fields.string("linkType", "hard")?;
    }
    LinkType::Hard => {}
  }

  dependencies(fields, "dependencies", entry.dependencies().iter())?;
  dependencies(fields, "peerDependencies", entry.peer_dependencies().iter())?;

  let bins = entry.bin().iter();
  if bins.len() != 0 {
    fields.nested("bin", bins.len(), |fields| {
      for (name, path) in bins {
        fields.string(name, path)?;
      }
      Ok(())
    })?;
  }
  let dep_meta = entry.dependencies_meta().iter();
  if dep_meta.len() != 0 {
    fields.nested("dependenciesMeta", dep_meta.len(), |fields| {
      for (ident, value) in dep_meta {
        fields.object(&ident_key(ident), |fields| {
          for (key, value) in [
            ("built", value.built),
            ("optional", value.optional),
            ("unplugged", value.unplugged),
          ] {
            if let Some(value) = value {
              fields.string(key, flag(value))?;
            }
          }
          Ok(())
        })?;
      }
      Ok(())
    })?;
  }
  let peer_meta = entry.peer_dependencies_meta().iter();
  if peer_meta.len() != 0 {
    fields.nested("peerDependenciesMeta", peer_meta.len(), |fields| {
      for (ident, value) in peer_meta {
        fields.object(&ident_key(ident), |fields| {
          fields.string("optional", flag(value.optional))
        })?;
      }
      Ok(())
    })?;
  }
  Ok(())
}

pub(crate) fn validate(lockfile: &Lockfile<'_>) -> Result<()> {
  if lockfile.has_instance_graph() || !lockfile.compact().is_empty() {
    return Err(Error::from_reason(
      "Object output supports standard Yarn lockfiles, not instance graph or compact extensions",
    ));
  }
  if !lockfile.remaining().trim().is_empty() {
    return Err(Error::from_reason(
      "Unparsed input remains after the lockfile",
    ));
  }

  Ok(())
}

pub(crate) fn write_lockfile(
  lockfile: &Lockfile<'_>,
  keys: Option<&HashSet<&str>>,
  fields: &mut impl WriteFields,
) -> Result<()> {
  let source = lockfile.source();
  fields.object("__metadata", |fields| {
    let metadata = lockfile.metadata();
    fields.string("version", metadata.version)?;
    if !metadata.cache_key.is_empty() {
      fields.string("cacheKey", metadata.cache_key)?;
    }
    Ok(())
  })?;

  let mut entries = lockfile.entries().peekable();
  while let Some(entry) = entries.next() {
    let key = descriptor_key(entry.descriptors());
    if keys.is_some_and(|keys| !keys.contains(key.as_ref())) {
      continue;
    }
    let section_end = entries
      .peek()
      .and_then(|next| entry_offset(source, *next))
      .unwrap_or(source.len());
    let input = entry_offset(source, entry).and_then(|start| source.get(start..section_end));
    fields.object(&key, |fields| package(fields, entry, input))?;
  }
  Ok(())
}

pub fn serialize(lockfile: &Lockfile<'_>, keys: Option<&HashSet<&str>>) -> Result<String> {
  validate(lockfile)?;
  let source = lockfile.source();
  let capacity = keys.map_or(source.len(), |keys| {
    keys.len().saturating_mul(512).min(source.len())
  });
  let mut json = Vec::with_capacity(capacity);
  object(&mut json, |fields| write_lockfile(lockfile, keys, fields))?;
  String::from_utf8(json).map_err(|err| Error::from_reason(err.to_string()))
}
