//! Node bindings for the `berry` lockfile parser.
//! Note - this is a slim public API file.

mod materialize;
mod object;

use napi::Env;
use napi::bindgen_prelude::{
  Buffer, FromNapiValue, Function, JsObjectValue, Object, Unknown, ValidateNapiValue,
};
use napi::{JsValue, Status, sys};
use napi_derive::napi;

// NOTE: this is in lib.rs for now ,but eventually we may want to separate
// out the bindings, into its own crate

/// Parse a lockfile and return its number of package entries. Throws on
/// invalid UTF-8 and on parse errors (with line and column).
#[napi]
#[allow(clippy::needless_pass_by_value)] // The N-API boundary owns its decoded buffer.
pub fn parse(file_contents: Buffer) -> napi::Result<u32> {
  let lockfile = berry::parse_bytes(&file_contents).map_err(|e| {
    // The text before the error offset is valid, so line and column are exact.
    napi::Error::from_reason(e.describe(&String::from_utf8_lossy(&file_contents)))
  })?;
  Ok(u32::try_from(lockfile.len()).unwrap_or(u32::MAX))
}

/// Read (or memory-map) and parse the lockfile at `path`; returns its number
/// of package entries. Throws on I/O errors and on parse errors
/// (`path:line:column: message`).
#[napi]
#[allow(clippy::needless_pass_by_value)] // The N-API boundary owns its decoded string.
pub fn parse_file(path: String) -> napi::Result<u32> {
  let lockfile = berry::parse_file(&path).map_err(|e| napi::Error::from_reason(e.to_string()))?;
  Ok(u32::try_from(lockfile.len()).unwrap_or(u32::MAX))
}

fn as_object(
  env: Env,
  bytes: &[u8],
  keys: Option<&std::collections::HashSet<&str>>,
) -> napi::Result<Object<'static>> {
  let lockfile = berry::parse_bytes(bytes)
    .map_err(|e| napi::Error::from_reason(e.describe(&String::from_utf8_lossy(bytes))))?;
  if keys.is_none()
    && let Some(result) = materialize::try_object(&env, &lockfile)?
  {
    return Ok(result);
  }
  let text = object::serialize(&lockfile, keys)?;
  let global = env.get_global()?;
  let json: Object = global.get_named_property("JSON")?;
  let parse: Function<String, Object<'static>> = json.get_named_property("parse")?;
  parse.call(text)
}

// The renderer can read borrowed spans on Rust worker threads. Verify that
// only the calling isolate has access to the Buffer before borrowing bytes.
fn checked_buffer(env: &Env, input: Unknown<'_>) -> napi::Result<Buffer> {
  use std::ptr::null_mut;
  let handle = input.raw();
  let raw = env.raw();
  let mut backing = null_mut();
  let mut is_array_buffer = false;
  // SAFETY: handle is a live callback argument; validate it as a Node Buffer
  // and inspect its backing handle without reading or borrowing its bytes.
  unsafe { Buffer::validate(raw, handle)? };
  let inspect = unsafe {
    sys::napi_get_typedarray_info(
      raw,
      handle,
      null_mut(),
      null_mut(),
      null_mut(),
      &raw mut backing,
      null_mut(),
    )
  };
  if inspect != sys::Status::napi_ok {
    return Err(napi::Error::new(
      Status::from(inspect),
      "Cannot inspect Buffer backing".to_string(),
    ));
  }
  // SAFETY: the backing handle came from this callback's Buffer.
  let inspect = unsafe { sys::napi_is_arraybuffer(raw, backing, &raw mut is_array_buffer) };
  if inspect != sys::Status::napi_ok {
    return Err(napi::Error::new(
      Status::from(inspect),
      "Cannot inspect Buffer backing".to_string(),
    ));
  }
  if !is_array_buffer {
    return Err(napi::Error::new(
      Status::InvalidArg,
      "parseObject requires a Buffer backed by non-shared memory".to_string(),
    ));
  }
  // SAFETY: the Buffer was validated above and remains rooted by the callback.
  unsafe { Buffer::from_napi_value(raw, handle) }
}

/// Parse a standard Yarn lockfile into a JavaScript object.
///
/// Keys are grouped package descriptors, and scalars (including metadata
/// flags) are strings. The result uses the core parser's normalized views.
#[napi(
  ts_args_type = "fileContents: Buffer",
  ts_return_type = "import('./lockfile-types.js').LockfileObject"
)]
pub fn parse_object(env: Env, file_contents: Unknown<'_>) -> napi::Result<Object<'static>> {
  let file_contents = checked_buffer(&env, file_contents)?;
  as_object(env, &file_contents, None)
}

/// Parse and materialize only the requested package keys, plus metadata.
///
/// Selectors are exact keys of the full object, including grouped descriptors.
/// Unknown selectors are omitted and duplicate selectors don't duplicate entries.
#[napi(ts_return_type = "import('./lockfile-types.js').LockfileObject")]
#[allow(clippy::needless_pass_by_value)]
pub fn parse_selected(
  env: Env,
  file_contents: Buffer,
  keys: Vec<String>,
) -> napi::Result<Object<'static>> {
  let keys = keys.iter().map(String::as_str).collect();
  as_object(env, &file_contents, Some(&keys))
}
