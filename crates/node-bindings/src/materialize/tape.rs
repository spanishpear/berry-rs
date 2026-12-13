//! Render a checked private tape through the public Node-API surface.
use super::{Api, Context, Fields};
use napi::bindgen_prelude::Object;
use napi::{Env, Error, Result, sys};
use std::ptr::null_mut;

const V8_KEYS: [usize; 16] = [1, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 2, 13, 14, 15, 0];

fn corrupt() -> Error {
  Error::from_reason("Invalid comparison tape")
}

fn split_word(bytes: &[u8]) -> Result<(u32, &[u8])> {
  let (word, rest) = bytes.split_at_checked(4).ok_or_else(corrupt)?;
  Ok((u32::from_le_bytes(word.try_into().unwrap()), rest))
}

struct Reader<'a> {
  atoms: &'a mut [sys::napi_value],
  source: &'a str,
  tape: &'a [u8],
  side: &'a str,
}

impl<'a> Reader<'a> {
  fn chunk(source: &'a str, bytes: &'a [u8], atoms: &'a mut [sys::napi_value]) -> Result<Self> {
    let (limit, rest) = split_word(bytes)?;
    let (appendix, _) = split_word(rest)?;
    let limit = limit as usize;
    let appendix = appendix as usize;
    if limit < 8 || limit > appendix {
      return Err(corrupt());
    }
    let tape = bytes.get(8..limit).ok_or_else(corrupt)?;
    let side =
      std::str::from_utf8(bytes.get(appendix..).ok_or_else(corrupt)?).map_err(|_| corrupt())?;
    Ok(Self {
      atoms,
      source,
      tape,
      side,
    })
  }

  #[inline]
  fn word(&mut self) -> Result<u32> {
    let (word, rest) = split_word(self.tape)?;
    self.tape = rest;
    Ok(word)
  }

  #[inline]
  fn token(&mut self, cx: &Context<'_>, key: bool) -> Result<sys::napi_value> {
    let mut w = self.word()?;
    let mut def = None;
    if w & 0xf000_0000 == 0xe000_0000 {
      let handle = self
        .atoms
        .get((w & 0x0fff_ffff) as usize)
        .copied()
        .ok_or_else(corrupt)?;
      if handle.is_null() {
        return Err(corrupt());
      }
      return Ok(handle);
    } else if w & 0xf000_0000 == 0xd000_0000 {
      def = Some((w & 0x0fff_ffff) as usize);
      w = self.word()?;
    }
    if w >= 0xf000_0000 {
      return cx
        .values
        .get((w & 0x0fff_ffff) as usize)
        .copied()
        .ok_or_else(corrupt);
    }
    let (s, offset, len) = if w < 0x8000_0000 {
      (self.source, (w & 0x01ff_ffff) as usize, (w >> 25) as usize)
    } else if w < 0xc000_0000 {
      (
        self.source,
        (w & 0x3fff_ffff) as usize,
        self.word()? as usize,
      )
    } else {
      (
        self.side,
        self
          .side
          .len()
          .checked_sub((w & 0x3fff_ffff) as usize)
          .ok_or_else(corrupt)?,
        self.word()? as usize,
      )
    };
    let value = cx.tape_string(
      s.get(offset..offset.saturating_add(len))
        .ok_or_else(corrupt)?,
      key,
    )?;
    if let Some(id) = def {
      *self.atoms.get_mut(id).ok_or_else(corrupt)? = value;
    }
    Ok(value)
  }

  fn flags(&mut self, cx: &Context<'_>, peer: bool) -> Result<sys::napi_value> {
    let mask = self.word()?;
    let mut object = Fields::new(cx, 3, false);
    for (k, bits) in if peer {
      [(13, 0), (13, 0), (13, if mask != 0 { 3 } else { 1 })]
    } else {
      [(12, mask), (13, mask >> 2), (14, mask >> 4)]
    } {
      if bits & 3 != 0 {
        object.push(
          cx.keys[V8_KEYS[k]],
          cx.values[if bits & 2 != 0 { 4 } else { 5 }],
        );
      }
    }
    object.finish()
  }

  fn map(&mut self, cx: &Context<'_>, kind: usize) -> Result<sys::napi_value> {
    let n = self.word()? as usize;
    if n > self.tape.len() / 8 {
      return Err(corrupt());
    }
    let mut object = Fields::new(cx, n, true);
    for _ in 0..n {
      let key = self.token(cx, true)?;
      let value = if kind == 0 {
        self.token(cx, false)?
      } else {
        self.flags(cx, kind == 2)?
      };
      object.push(key, value);
    }
    object.finish()
  }

  fn package(&mut self, cx: &Context<'_>) -> Result<sys::napi_value> {
    let mask = self.word()?;
    let mut object = Fields::new(cx, 11, false);
    for (i, &key) in V8_KEYS[..5].iter().enumerate() {
      if mask & (1 << i) != 0 {
        object.push(cx.keys[key], self.token(cx, false)?);
      }
    }
    if mask & 32 != 0 {
      object.push(
        cx.keys[V8_KEYS[5]],
        cx.values[if mask & 2048 != 0 { 2 } else { 1 }],
      );
    }
    for (i, &key) in V8_KEYS[6..11].iter().enumerate() {
      if mask & (64 << i) != 0 {
        object.push(cx.keys[key], self.map(cx, i.saturating_sub(2))?);
      }
    }
    object.finish()
  }
}

pub(super) fn render(env: &Env, api: Api, source: &str, encoded: &[u8]) -> Result<Object<'static>> {
  let (chunks, rest) = split_word(encoded)?;
  let (width, bytes) = split_word(rest)?;
  let width = width as usize;
  if width < 8 || chunks == 0 || (chunks as usize) > bytes.len() / width {
    return Err(corrupt());
  }
  let cx = Context::new(env, api, source, false)?;
  let mut root = Fields::new(&cx, source.len() / 768, true);
  let mut atoms = vec![null_mut(); 1 << 14];
  for (i, shard) in bytes.chunks_exact(width).take(chunks as usize).enumerate() {
    atoms.fill(null_mut());
    let mut reader = Reader::chunk(source, shard, &mut atoms)?;
    if i == 0 {
      let cache_key = reader.word()?;
      let mut metadata = Fields::new(&cx, 2, false);
      metadata.push(cx.keys[1], reader.token(&cx, false)?);
      if cache_key != 0 {
        metadata.push(cx.keys[2], reader.token(&cx, false)?);
      }
      root.push(cx.keys[0], metadata.finish()?);
    }
    while !reader.tape.is_empty() {
      let key = reader.token(&cx, true)?;
      let package = reader.package(&cx)?;
      root.push(key, package);
    }
  }
  Ok(Object::from_raw(env.raw(), root.finish()?))
}
