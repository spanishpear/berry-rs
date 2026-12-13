//! Rust-only object construction through opaque Node-API handles.
//!
//! Shared traversal in object.rs keeps the same field semantics as the stable
//! JSON bridge. There are no V8 handles, C++ sidecar, or JS-owned tapes here.

use crate::object::{self, WriteFields};
use berry::Lockfile;
use napi::bindgen_prelude::Object;
use napi::{Env, Error, Result, Status, sys};
use std::ffi::c_char;
use std::ptr::null_mut;

type Bulk = unsafe extern "C" fn(
  sys::napi_env,
  sys::napi_value,
  *const sys::napi_value,
  *const sys::napi_value,
  usize,
  *mut sys::napi_value,
) -> sys::napi_status;
type PropertyKey = unsafe extern "C" fn(
  sys::napi_env,
  *const c_char,
  usize,
  *mut sys::napi_value,
) -> sys::napi_status;

#[derive(Clone, Copy)]
struct Api {
  bulk: Bulk,
  property_key: Option<PropertyKey>,
}

#[cfg(all(target_os = "linux", target_env = "gnu"))]
fn load_api() -> Option<Api> {
  use std::ffi::c_void;
  use std::sync::OnceLock;

  #[link(name = "dl")]
  unsafe extern "C" {
    fn dlsym(handle: *mut c_void, name: *const c_char) -> *mut c_void;
  }

  static API: OnceLock<Option<Api>> = OnceLock::new();
  *API.get_or_init(|| {
    // RTLD_DEFAULT is null on Linux GNU. These process-owned symbols, when
    // present, have the public C signatures declared in js_native_api.h.
    // SAFETY: the names are static C strings; no library is loaded/unloaded.
    let bulk = unsafe {
      dlsym(
        null_mut(),
        c"node_api_create_object_with_properties".as_ptr(),
      )
    };
    if bulk.is_null() {
      return None;
    }
    // SAFETY: this symbol has the Bulk C signature on the supported ABI.
    let bulk = unsafe { std::mem::transmute::<*mut c_void, Bulk>(bulk) };
    // SAFETY: same dynamic lookup contract as above.
    let property_key = unsafe { dlsym(null_mut(), c"node_api_create_property_key_utf8".as_ptr()) };
    let property_key = if property_key.is_null() {
      None
    } else {
      // SAFETY: this symbol has the PropertyKey C signature on this ABI.
      Some(unsafe { std::mem::transmute::<*mut c_void, PropertyKey>(property_key) })
    };
    Some(Api { bulk, property_key })
  })
}

#[cfg(not(all(target_os = "linux", target_env = "gnu")))]
const fn load_api() -> Option<Api> {
  None
}

fn status(value: sys::napi_status, operation: &'static str) -> Result<()> {
  if value == sys::Status::napi_ok {
    Ok(())
  } else {
    Err(Error::new(Status::from(value), operation))
  }
}

fn create_object(env: &Env) -> Result<sys::napi_value> {
  let mut out = null_mut();
  // SAFETY: env is the current callback's Node environment and out is valid.
  status(
    unsafe { sys::napi_create_object(env.raw(), &raw mut out) },
    "create object",
  )?;
  Ok(out)
}

struct LocalScope<'env> {
  env: &'env Env,
  raw: sys::napi_escapable_handle_scope,
}

impl<'env> LocalScope<'env> {
  fn open(env: &'env Env) -> Result<Self> {
    let mut raw = null_mut();
    // SAFETY: this opens a child scope of the current Node callback.
    status(
      unsafe { sys::napi_open_escapable_handle_scope(env.raw(), &raw mut raw) },
      "open object scope",
    )?;
    Ok(Self { env, raw })
  }

  fn escape(self, local: sys::napi_value) -> Result<sys::napi_value> {
    let mut parent = null_mut();
    // SAFETY: callers pass a value from this active child scope. Consuming self
    // permits only one escape; Drop closes it after the result is transferred.
    status(
      unsafe { sys::napi_escape_handle(self.env.raw(), self.raw, local, &raw mut parent) },
      "escape object scope",
    )?;
    Ok(parent)
  }
}

impl Drop for LocalScope<'_> {
  fn drop(&mut self) {
    // SAFETY: this exclusively owns the topmost child scope and closes it
    // exactly once, including on errors. Context stays on the same JS thread.
    let _ = unsafe { sys::napi_close_escapable_handle_scope(self.env.raw(), self.raw) };
  }
}

const KEYS: [&str; 16] = [
  "__metadata",
  "version",
  "cacheKey",
  "resolution",
  "checksum",
  "conditions",
  "languageName",
  "linkType",
  "dependencies",
  "peerDependencies",
  "bin",
  "dependenciesMeta",
  "peerDependenciesMeta",
  "built",
  "optional",
  "unplugged",
];
const VALUES: [&str; 7] = ["node", "hard", "soft", "unknown", "true", "false", ""];

struct Context<'env> {
  env: &'env Env,
  api: Api,
  prototype: sys::napi_value,
  keys: [sys::napi_value; KEYS.len()],
  values: [sys::napi_value; VALUES.len()],
}

impl<'env> Context<'env> {
  fn new(env: &'env Env, api: Api) -> Result<Self> {
    let ordinary = create_object(env)?;
    let mut prototype = null_mut();
    // SAFETY: ordinary was allocated in this callback; looking up its
    // prototype does not consult a mutable global Object binding.
    status(
      unsafe { sys::napi_get_prototype(env.raw(), ordinary, &raw mut prototype) },
      "read intrinsic Object prototype",
    )?;
    let mut cx = Self {
      env,
      api,
      prototype,
      keys: [null_mut(); KEYS.len()],
      values: [null_mut(); VALUES.len()],
    };
    // These handles are in the outer callback scope, so they are available
    // to every child scope and are never cached across callbacks or workers.
    for (i, key) in KEYS.into_iter().enumerate() {
      cx.keys[i] = cx.string(key, true)?;
    }
    for (i, value) in VALUES.into_iter().enumerate() {
      cx.values[i] = cx.string(value, false)?;
    }
    Ok(cx)
  }

  fn string(&self, input: &str, key: bool) -> Result<sys::napi_value> {
    let mut out = null_mut();
    let bytes = input.as_ptr().cast();
    let length = isize::try_from(input.len())
      .map_err(|_| Error::from_reason("Lockfile string is too large"))?;
    // SAFETY: input is a valid Rust string for the duration of the C call;
    // Node copies it synchronously. The selected ABI uses explicit lengths.
    let result = unsafe {
      if let (true, Some(create_key)) = (key, self.api.property_key) {
        create_key(self.env.raw(), bytes, input.len(), &raw mut out)
      } else if input.is_ascii() {
        sys::napi_create_string_latin1(self.env.raw(), bytes, length, &raw mut out)
      } else {
        sys::napi_create_string_utf8(self.env.raw(), bytes, length, &raw mut out)
      }
    };
    status(result, "create lockfile string")?;
    Ok(out)
  }

  fn key(&self, name: &str) -> Result<sys::napi_value> {
    KEYS
      .iter()
      .position(|key| *key == name)
      .map_or_else(|| self.string(name, true), |i| Ok(self.keys[i]))
  }

  fn value(&self, text: &str) -> Result<sys::napi_value> {
    VALUES
      .iter()
      .position(|value| *value == text)
      .map_or_else(|| self.string(text, false), |i| Ok(self.values[i]))
  }
}

struct Fields<'a> {
  cx: &'a Context<'a>,
  bulk: bool,
  names: Vec<sys::napi_value>,
  values: Vec<sys::napi_value>,
}

impl<'a> Fields<'a> {
  fn new(cx: &'a Context<'a>, size: usize, bulk: bool) -> Self {
    Self {
      cx,
      bulk,
      names: Vec::with_capacity(size),
      values: Vec::with_capacity(size),
    }
  }

  fn push(&mut self, name: sys::napi_value, value: sys::napi_value) {
    self.names.push(name);
    self.values.push(value);
  }

  fn finish(self) -> Result<sys::napi_value> {
    let env = self.cx.env;
    let n = self.names.len();
    if self.bulk {
      let mut out = null_mut();
      // SAFETY: names and values have equal lengths; all handles and the
      // ordinary prototype are live in this callback. The C call consumes
      // both borrowed arrays synchronously.
      status(
        unsafe {
          (self.cx.api.bulk)(
            env.raw(),
            self.cx.prototype,
            self.names.as_ptr(),
            self.values.as_ptr(),
            n,
            &raw mut out,
          )
        },
        "bulk-create lockfile object",
      )?;
      return Ok(out);
    }

    let object = create_object(env)?;
    let attributes = sys::PropertyAttributes::writable
      | sys::PropertyAttributes::enumerable
      | sys::PropertyAttributes::configurable;
    let properties: Vec<_> = self
      .names
      .into_iter()
      .zip(self.values)
      .map(|(name, value)| sys::napi_property_descriptor {
        utf8name: std::ptr::null(),
        name,
        method: None,
        getter: None,
        setter: None,
        value,
        attributes,
        data: null_mut(),
      })
      .collect();
    // SAFETY: this defines own data properties on a new ordinary object.
    // No setters or callbacks are installed or invoked.
    status(
      unsafe { sys::napi_define_properties(env.raw(), object, n, properties.as_ptr()) },
      "define lockfile data properties",
    )?;
    Ok(object)
  }
}

impl WriteFields for Fields<'_> {
  fn string(&mut self, key: &str, value: &str) -> Result<()> {
    self.push(self.cx.key(key)?, self.cx.value(value)?);
    Ok(())
  }

  fn nested(
    &mut self,
    key: &str,
    map_size: usize,
    write: impl FnOnce(&mut Self) -> Result<()>,
  ) -> Result<()> {
    let name = self.cx.key(key)?;
    let scope = LocalScope::open(self.cx.env)?;
    let mut child = Self::new(
      self.cx,
      if map_size == 0 { 11 } else { map_size },
      map_size > 8,
    );
    write(&mut child)?;
    let value = scope.escape(child.finish()?)?;
    self.push(name, value);
    Ok(())
  }
}

pub fn try_object(env: &Env, lockfile: &Lockfile<'_>) -> Result<Option<Object<'static>>> {
  let Some(api) = load_api() else {
    return Ok(None);
  };
  let mut runtime = std::ptr::null();
  // SAFETY: env is the current callback's environment and runtime is a
  // writable out pointer. Node supplies an immutable process-owned record.
  status(
    unsafe { sys::napi_get_node_version(env.raw(), &raw mut runtime) },
    "read Node runtime version",
  )?;
  // SAFETY: a nonnull result refers to the version record owned by Node.
  let Some(runtime) = (unsafe { runtime.as_ref() }) else {
    return Ok(None);
  };
  // The API is experimental, so do not assume future versions kept its ABI.
  if (runtime.major, runtime.minor, runtime.patch) != (24, 24, 0) {
    return Ok(None);
  }
  // Keep the fast path bounded; the stable path still handles larger inputs.
  if lockfile.len() > 100_000 || lockfile.source().len() > 64_000_000 {
    return Ok(None);
  }
  object::validate(lockfile)?;
  let cx = Context::new(env, api)?;
  let mut root = Fields::new(&cx, lockfile.len() + 1, true);
  object::write_lockfile(lockfile, None, &mut root)?;
  Ok(Some(Object::from_raw(env.raw(), root.finish()?)))
}
