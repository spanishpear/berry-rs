//! Rust-only object construction through opaque Node-API handles.
//!
//! Shared traversal in object.rs keeps the same field semantics as the stable
//! JSON bridge. There are no V8 handles, C++ sidecar, or JS-owned tapes here.

use crate::object::{self, WriteFields};
use berry::Lockfile;
use napi::bindgen_prelude::Object;
use napi::{Env, Error, Result, Status, sys};
use std::cell::RefCell;
use std::ffi::c_char;
use std::ptr::null_mut;
use std::sync::OnceLock;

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
  latin1_key: Option<PropertyKey>,
}

#[cfg(all(target_os = "linux", target_env = "gnu"))]
fn load_api() -> Option<Api> {
  use std::ffi::c_void;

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
    // SAFETY: the Latin-1 variant has the same ABI as the UTF-8 variant.
    let latin1_key = unsafe {
      let ptr = dlsym(null_mut(), c"node_api_create_property_key_latin1".as_ptr());
      (!ptr.is_null()).then(|| std::mem::transmute::<*mut c_void, PropertyKey>(ptr))
    };
    Some(Api {
      bulk,
      property_key,
      latin1_key,
    })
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

const CACHE_SIZE: usize = 1 << 15;
const MAX_SHORT: usize = 48;
#[derive(Clone, Copy)]
struct Slot {
  offset: u32,
  len: u32,
  handle: sys::napi_value,
}
const EMPTY: Slot = Slot {
  offset: 0,
  len: 0,
  handle: null_mut(),
};

struct Context<'env> {
  env: &'env Env,
  source: &'env str,
  api: Api,
  prototype: sys::napi_value,
  keys: [sys::napi_value; KEYS.len()],
  values: [sys::napi_value; VALUES.len()],
  short_keys: RefCell<Vec<Slot>>,
  short_values: RefCell<Vec<Slot>>,
  descriptors: RefCell<[sys::napi_property_descriptor; INLINE]>,
}

impl<'env> Context<'env> {
  fn new(env: &'env Env, api: Api, source: &'env str, cache_strings: bool) -> Result<Self> {
    let ordinary = create_object(env)?;
    let mut prototype = null_mut();
    // SAFETY: ordinary was allocated in this callback; looking up its
    // prototype does not consult a mutable global Object binding.
    status(
      unsafe { sys::napi_get_prototype(env.raw(), ordinary, &raw mut prototype) },
      "read intrinsic Object prototype",
    )?;
    let cache_size = if cache_strings {
      (source.len() / 48)
        .next_power_of_two()
        .clamp(64, CACHE_SIZE)
    } else {
      64
    };
    let mut cx = Self {
      env,
      source,
      api,
      prototype,
      keys: [null_mut(); KEYS.len()],
      values: [null_mut(); VALUES.len()],
      short_keys: RefCell::new(vec![EMPTY; cache_size]),
      short_values: RefCell::new(vec![EMPTY; cache_size]),
      descriptors: RefCell::new([EMPTY_DESCRIPTOR; INLINE]),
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
    self.make_string(input, key, input.is_ascii())
  }

  fn tape_string(&self, input: &str, key: bool) -> Result<sys::napi_value> {
    // The caller checks the source once, and the private encoder rejects a
    // non-ASCII appendix. Each shard already deduplicates its own atoms.
    debug_assert!(input.is_ascii());
    self.make_string(input, key, true)
  }

  fn make_string(&self, input: &str, key: bool, ascii: bool) -> Result<sys::napi_value> {
    let mut out = null_mut();
    let bytes = input.as_ptr().cast();
    let length = isize::try_from(input.len())
      .map_err(|_| Error::from_reason("Lockfile string is too large"))?;
    // SAFETY: input is a valid Rust string for the duration of the C call;
    // Node copies it synchronously. The selected ABI uses explicit lengths.
    let key_api = if ascii {
      self.api.latin1_key.or(self.api.property_key)
    } else {
      self.api.property_key
    };
    let result = unsafe {
      if let (true, Some(create_key)) = (key, key_api) {
        create_key(self.env.raw(), bytes, input.len(), &raw mut out)
      } else if ascii {
        sys::napi_create_string_latin1(self.env.raw(), bytes, length, &raw mut out)
      } else {
        sys::napi_create_string_utf8(self.env.raw(), bytes, length, &raw mut out)
      }
    };
    status(result, "create lockfile string")?;
    Ok(out)
  }

  fn cached(&self, input: &str, key: bool) -> Result<sys::napi_value> {
    let bytes = input.as_bytes();
    let len = bytes.len();
    if len > MAX_SHORT {
      return self.string(input, key);
    }
    // Store offsets into the immutable source, never pointers to temporary
    // grouped descriptor keys or decoded condition text.
    let Some(offset) = (input.as_ptr() as usize)
      .checked_sub(self.source.as_ptr() as usize)
      .filter(|offset| offset.saturating_add(len) <= self.source.len())
    else {
      return self.string(input, key);
    };
    let (first, last) = if len >= 4 {
      (
        u32::from_ne_bytes(bytes[..4].try_into().unwrap()),
        u32::from_ne_bytes(bytes[len - 4..].try_into().unwrap()),
      )
    } else {
      let mut first = [0; 4];
      first[..len].copy_from_slice(bytes);
      (u32::from_ne_bytes(first), 0)
    };
    let hash = first.wrapping_mul(0x9e37_79b1)
      ^ last.wrapping_mul(0x85eb_ca6b)
      ^ (u32::try_from(len).unwrap()).wrapping_mul(0xc2b2_ae35);
    let mut cache = if key {
      self.short_keys.borrow_mut()
    } else {
      self.short_values.borrow_mut()
    };
    let bucket = (hash ^ (hash >> 16)) as usize & (cache.len() - 1);
    let slot = &mut cache[bucket];
    let previous = slot.offset as usize;
    if !slot.handle.is_null()
      && slot.len as usize == len
      && self.source.as_bytes()[previous..previous + len] == *bytes
    {
      return Ok(slot.handle);
    }
    let handle = self.string(input, key)?;
    slot.offset = u32::try_from(offset).expect("bounded source size");
    slot.len = u32::try_from(len).expect("bounded short string");
    slot.handle = handle;
    Ok(handle)
  }

  fn key(&self, name: &str) -> Result<sys::napi_value> {
    let i = match name {
      "__metadata" => 0,
      "version" => 1,
      "cacheKey" => 2,
      "resolution" => 3,
      "checksum" => 4,
      "conditions" => 5,
      "languageName" => 6,
      "linkType" => 7,
      "dependencies" => 8,
      "peerDependencies" => 9,
      "bin" => 10,
      "dependenciesMeta" => 11,
      "peerDependenciesMeta" => 12,
      "built" => 13,
      "optional" => 14,
      "unplugged" => 15,
      _ => return self.cached(name, true),
    };
    Ok(self.keys[i])
  }

  fn value(&self, text: &str) -> Result<sys::napi_value> {
    let i = match text {
      "node" => 0,
      "hard" => 1,
      "soft" => 2,
      "unknown" => 3,
      "true" => 4,
      "false" => 5,
      "" => 6,
      _ => return self.cached(text, false),
    };
    Ok(self.values[i])
  }
}

const INLINE: usize = 24;
const EMPTY_DESCRIPTOR: sys::napi_property_descriptor = sys::napi_property_descriptor {
  utf8name: std::ptr::null(),
  name: null_mut(),
  method: None,
  getter: None,
  setter: None,
  value: null_mut(),
  attributes: sys::PropertyAttributes::writable
    | sys::PropertyAttributes::enumerable
    | sys::PropertyAttributes::configurable,
  data: null_mut(),
};
struct Pairs {
  len: usize,
  keys: [sys::napi_value; INLINE],
  vals: [sys::napi_value; INLINE],
  heap: Option<(Vec<sys::napi_value>, Vec<sys::napi_value>)>,
}
impl Pairs {
  fn new(size: usize) -> Self {
    Self {
      len: 0,
      keys: [null_mut(); INLINE],
      vals: [null_mut(); INLINE],
      heap: (size > INLINE).then(|| (Vec::with_capacity(size), Vec::with_capacity(size))),
    }
  }
  fn push(&mut self, name: sys::napi_value, value: sys::napi_value) {
    if self.len == INLINE && self.heap.is_none() {
      let (mut keys, mut vals) = (
        Vec::with_capacity(2 * INLINE),
        Vec::with_capacity(2 * INLINE),
      );
      keys.extend_from_slice(&self.keys);
      vals.extend_from_slice(&self.vals);
      self.heap = Some((keys, vals));
    }
    if let Some((keys, vals)) = &mut self.heap {
      keys.push(name);
      vals.push(value);
    } else {
      self.keys[self.len] = name;
      self.vals[self.len] = value;
    }
    self.len += 1;
  }
  fn slices(&self) -> (&[sys::napi_value], &[sys::napi_value]) {
    self.heap.as_ref().map_or_else(
      || (&self.keys[..self.len], &self.vals[..self.len]),
      |(keys, vals)| (keys.as_slice(), vals.as_slice()),
    )
  }
}

struct Fields<'a> {
  cx: &'a Context<'a>,
  bulk: bool,
  pairs: Pairs,
}

impl<'a> Fields<'a> {
  fn new(cx: &'a Context<'a>, size: usize, bulk: bool) -> Self {
    Self {
      cx,
      bulk,
      pairs: Pairs::new(size),
    }
  }

  fn push(&mut self, name: sys::napi_value, value: sys::napi_value) {
    self.pairs.push(name, value);
  }

  fn finish(self) -> Result<sys::napi_value> {
    let env = self.cx.env;
    let (names, values) = self.pairs.slices();
    let n = names.len();
    if self.bulk || n > INLINE {
      let mut out = null_mut();
      // SAFETY: names and values have equal lengths; all handles and the
      // ordinary prototype are live in this callback. The C call consumes
      // both borrowed arrays synchronously.
      status(
        unsafe {
          (self.cx.api.bulk)(
            env.raw(),
            self.cx.prototype,
            names.as_ptr(),
            values.as_ptr(),
            n,
            &raw mut out,
          )
        },
        "bulk-create lockfile object",
      )?;
      return Ok(out);
    }

    let object = create_object(env)?;
    if n == 0 {
      return Ok(object);
    }
    let mut properties = self.cx.descriptors.borrow_mut();
    for ((name, value), property) in names.iter().zip(values).zip(properties.iter_mut()) {
      property.name = *name;
      property.value = *value;
    }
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
    let name = if self.bulk {
      self.cx.cached(key, true)?
    } else {
      self.cx.key(key)?
    };
    self.push(name, self.cx.value(value)?);
    Ok(())
  }

  fn nested(
    &mut self,
    key: &str,
    map_size: usize,
    write: impl FnOnce(&mut Self) -> Result<()>,
  ) -> Result<()> {
    let name = if self.bulk {
      self.cx.cached(key, true)?
    } else {
      self.cx.key(key)?
    };
    let mut child = Self::new(
      self.cx,
      if map_size == 0 { 11 } else { map_size },
      map_size >= 8,
    );
    write(&mut child)?;
    let value = child.finish()?;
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
  if lockfile.source().len() >= 512_000
    && let Some(result) = try_private_tape(*env, api, lockfile)?
  {
    return Ok(Some(result));
  }
  let cx = Context::new(env, api, lockfile.source(), true)?;
  let mut root = Fields::new(&cx, lockfile.len() + 1, true);
  object::write_lockfile(lockfile, None, &mut root)?;
  Ok(Some(Object::from_raw(env.raw(), root.finish()?)))
}

mod segments;
mod tape;

thread_local! {
  static TAPE_SCRATCH: RefCell<Vec<u8>> = const { RefCell::new(Vec::new()) };
}

static POOL: OnceLock<Option<rayon::ThreadPool>> = OnceLock::new();

fn try_private_tape(
  env: Env,
  api: Api,
  lockfile: &Lockfile<'_>,
) -> Result<Option<Object<'static>>> {
  let source = lockfile.source();
  if !source.is_ascii() {
    return Ok(None);
  }
  let len = source.len() / 2 + 4096;
  TAPE_SCRATCH.with(|scratch| {
    let Ok(mut scratch) = scratch.try_borrow_mut() else {
      return Ok(None);
    };
    let extra = len.saturating_sub(scratch.len());
    if scratch.try_reserve_exact(extra).is_err() {
      return Ok(None);
    }
    scratch.resize(len, 0);
    let pool = POOL.get_or_init(|| {
      let workers = std::thread::available_parallelism().map_or(1, |n| n.get().min(4));
      rayon::ThreadPoolBuilder::new()
        .num_threads(workers)
        .build()
        .ok()
    });
    let Some(pool) = pool else { return Ok(None) };
    let scratch = scratch.as_mut_slice();
    let written = pool.install(|| segments::serialize(lockfile, scratch));
    if written {
      return tape::render(&env, api, source, scratch).map(Some);
    }
    Ok(None)
  })
}
