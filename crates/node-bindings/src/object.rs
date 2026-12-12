//! Materialize the existing Rust lockfile views as JavaScript objects.

use berry::{Descriptors, EntryView, Ident, LinkType, Lockfile};
use napi::bindgen_prelude::{JsObjectValue, Object, ToNapiValue};
use napi::{Env, Error, Property, Result};
use std::borrow::Cow;

fn own<V: ToNapiValue>(env: Env, object: &mut Object<'_>, key: &str, value: V) -> Result<()> {
  // Dynamic dictionary keys must not invoke the inherited __proto__ setter.
  let property = Property::new()
    .with_name(&env, key)?
    .with_napi_value(&env, value)?;
  object.define_properties(&[property])
}

fn ident_key(ident: Ident<'_>) -> Cow<'_, str> {
  match ident.scope() {
    Some(_) => Cow::Owned(ident.to_string()),
    None => Cow::Borrowed(ident.name()),
  }
}

fn map<'env, 'src>(
  env: Env,
  values: impl Iterator<Item = berry::Descriptor<'src>>,
) -> Result<Object<'env>> {
  let mut object = Object::new(&env)?;
  for value in values {
    own(env, &mut object, &ident_key(value.ident()), value.range())?;
  }
  Ok(object)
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

// The core supplies defaults for two fields. Use the existing borrowed spans
// to tell whether those fields were actually present on ordinary Yarn entries.
fn entry_offset(source: &str, entry: EntryView<'_>) -> Option<usize> {
  let raw = entry.descriptors().first()?.raw()?;
  (raw.as_ptr() as usize).checked_sub(source.as_ptr() as usize)
}

fn flag(value: bool) -> &'static str {
  if value { "true" } else { "false" }
}

pub fn materialize<'env>(env: Env, lockfile: &Lockfile<'_>) -> Result<Object<'env>> {
  if lockfile.has_instance_graph() || !lockfile.compact().is_empty() {
    return Err(Error::from_reason(
      "parseObject supports standard Yarn lockfiles, not instance graph or compact extensions",
    ));
  }
  if !lockfile.remaining().trim().is_empty() {
    return Err(Error::from_reason(
      "Unparsed input remains after the lockfile",
    ));
  }

  let mut result = Object::new(&env)?;
  let mut metadata = Object::new(&env)?;
  let source_meta = lockfile.metadata();
  metadata.set("version", source_meta.version)?;
  if !source_meta.cache_key.is_empty() {
    metadata.set("cacheKey", source_meta.cache_key)?;
  }
  result.set("__metadata", metadata)?;

  let source = lockfile.source();
  let mut entries = lockfile.entries().peekable();
  while let Some(entry) = entries.next() {
    let section_end = entries
      .peek()
      .and_then(|next| entry_offset(source, *next))
      .unwrap_or(source.len());
    let input = entry_offset(source, entry).and_then(|start| source.get(start..section_end));
    let mut package = Object::new(&env)?;
    for (key, value) in [
      ("version", entry.version()),
      ("resolution", entry.resolution()),
      ("checksum", entry.checksum()),
      ("conditions", entry.conditions()),
    ] {
      if let Some(value) = value {
        package.set(key, value)?;
      }
    }
    let language = entry.language_name();
    if language != "unknown" || input.is_none_or(|text| text.contains("\n  languageName:")) {
      package.set("languageName", language)?;
    }
    match entry.link_type() {
      LinkType::Soft => package.set("linkType", "soft")?,
      LinkType::Hard if input.is_none_or(|text| text.contains("\n  linkType:")) => {
        package.set("linkType", "hard")?;
      }
      LinkType::Hard => {}
    }

    let deps = entry.dependencies().iter();
    if deps.len() != 0 {
      package.set("dependencies", map(env, deps)?)?;
    }
    let peers = entry.peer_dependencies().iter();
    if peers.len() != 0 {
      package.set("peerDependencies", map(env, peers)?)?;
    }
    let bins = entry.bin().iter();
    if bins.len() != 0 {
      let mut object = Object::new(&env)?;
      for (name, path) in bins {
        own(env, &mut object, name, path)?;
      }
      package.set("bin", object)?;
    }
    let dep_meta = entry.dependencies_meta().iter();
    if dep_meta.len() != 0 {
      let mut object = Object::new(&env)?;
      for (ident, value) in dep_meta {
        let mut meta = Object::new(&env)?;
        for (key, value) in [
          ("built", value.built),
          ("optional", value.optional),
          ("unplugged", value.unplugged),
        ] {
          if let Some(value) = value {
            meta.set(key, flag(value))?;
          }
        }
        own(env, &mut object, &ident_key(ident), meta)?;
      }
      package.set("dependenciesMeta", object)?;
    }
    let peer_meta = entry.peer_dependencies_meta().iter();
    if peer_meta.len() != 0 {
      let mut object = Object::new(&env)?;
      for (ident, value) in peer_meta {
        let mut meta = Object::new(&env)?;
        meta.set("optional", flag(value.optional))?;
        own(env, &mut object, &ident_key(ident), meta)?;
      }
      package.set("peerDependenciesMeta", object)?;
    }
    own(
      env,
      &mut result,
      &descriptor_key(entry.descriptors()),
      package,
    )?;
  }

  Ok(result)
}
