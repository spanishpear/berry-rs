//! Lazy, strict Yarn `patch:` reference parser and nested-source unwrapper.
//!
//! Yarn encodes patch references as:
//! `patch:<encoded-source>#<encoded-selector>[::<query-params>]`
//!
//! Parsing strips `::params` before splitting `source#selector`, strictly
//! percent-decodes `source` and `selector` before splitting the selector on `&`,
//! decodes `+` as space only inside `::params` bindings, preserves duplicate
//! parameters, bare flags, raw hash text, and ordered patch specs, and unwraps
//! nested patch sources inside-out with an explicit depth bound.

use crate::ident::{Locator, SyntaxError, SyntaxErrorKind};
use std::borrow::Cow;

/// Maximum nesting depth when unwrapping nested `patch:` sources inside-out.
pub const MAX_PATCH_DEPTH: usize = 32;

/// Parsed `patch:` reference with lazily iterated specs and `::` bindings.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Patch<'s> {
  /// Strictly percent-decoded source locator or descriptor string.
  pub source: Cow<'s, str>,
  /// Strictly percent-decoded selector string (before splitting on `&`).
  pub selector: Cow<'s, str>,
  /// Raw parameter string after `::`, if present (decoded lazily by [`Self::params`]).
  pub raw_params: Option<&'s str>,
}

/// One ordered patch entry inside a decoded [`Patch::selector`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PatchSpec<'a> {
  /// Exact raw spec slice from the decoded selector.
  pub raw: &'a str,
  /// Whether this spec carries an `optional!` prefix.
  pub optional: bool,
  /// Target path or `builtin<...>` specifier (with any `optional!` prefix stripped).
  pub target: &'a str,
}

impl<'a> PatchSpec<'a> {
  /// Whether this spec names a Yarn built-in patch (`builtin<...>`).
  #[inline]
  #[must_use]
  pub fn is_builtin(self) -> bool {
    self.builtin_name().is_some()
  }

  /// Extract the inner name of a `builtin<name>` spec, if applicable.
  #[inline]
  #[must_use]
  pub fn builtin_name(self) -> Option<&'a str> {
    self
      .target
      .strip_prefix("builtin<")
      .and_then(|s| s.strip_suffix('>'))
  }
}

/// One ordered `::` binding parameter or bare flag from a [`Patch`].
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct PatchParam<'s> {
  /// Query-decoded parameter key (`+` decoded as space, `%XX` strictly decoded).
  pub key: Cow<'s, str>,
  /// Query-decoded parameter value, or `None` for a bare flag without `=`.
  pub value: Option<Cow<'s, str>>,
  /// Exact raw `&`-delimited parameter text from the original input.
  pub raw: &'s str,
}

/// One owned patch layer in an inside-out nested patch chain ([`PatchChain`]).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct OwnedPatchLayer {
  /// Decoded source string of this layer.
  pub source: String,
  /// Decoded selector string of this layer.
  pub selector: String,
  /// Raw `::params` string of this layer, if present.
  pub raw_params: Option<String>,
}

impl OwnedPatchLayer {
  /// Borrow this layer as a [`Patch`] to iterate its [`Patch::specs`] or [`Patch::params`].
  #[inline]
  #[must_use]
  pub fn as_patch(&self) -> Patch<'_> {
    Patch {
      source: Cow::Borrowed(&self.source),
      selector: Cow::Borrowed(&self.selector),
      raw_params: self.raw_params.as_deref(),
    }
  }
}

/// Result of unwrapping a (possibly nested) [`Patch`] source inside-out.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct PatchChain {
  /// Innermost non-patch base locator string (e.g. `is-odd@npm:3.0.1`).
  pub base: String,
  /// Ordered patch layers from innermost (applied first) to outermost (applied last).
  pub layers: Vec<OwnedPatchLayer>,
}

impl PatchChain {
  /// Parse [`Self::base`] as a strict [`Locator`] borrowing from `self`.
  #[inline]
  pub fn base_locator(&self) -> Result<Locator<'_>, SyntaxError> {
    Locator::parse(&self.base)
  }
}

impl<'s> Patch<'s> {
  /// Parse a `patch:` reference string.
  ///
  /// Strips `::params` before splitting `source#selector` and strictly
  /// percent-decodes `source` and `selector` (without translating `+`).
  pub fn parse(raw: &'s str) -> Result<Self, SyntaxError> {
    let Some(body) = raw.strip_prefix("patch:") else {
      return Err(SyntaxError::new(SyntaxErrorKind::InvalidPatch, 0));
    };
    let prefix_len = "patch:".len();
    let (core, raw_params) = match body.split_once("::") {
      Some((core, params)) => (core, Some(params)),
      None => (body, None),
    };
    let Some(hash) = memchr::memchr(b'#', core.as_bytes()) else {
      return Err(SyntaxError::new(SyntaxErrorKind::InvalidPatch, prefix_len));
    };
    let enc_source = &core[..hash];
    let enc_selector = &core[hash + 1..];
    if enc_source.is_empty() || enc_selector.is_empty() {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidPatch,
        prefix_len + hash,
      ));
    }
    let source = percent_decode(enc_source, false, prefix_len)?;
    let selector = percent_decode(enc_selector, false, prefix_len + hash + 1)?;
    Ok(Self {
      source,
      selector,
      raw_params,
    })
  }

  /// Parse [`Self::source`] as a strict [`Locator`] borrowing from `self`.
  #[inline]
  pub fn source_locator(&self) -> Result<Locator<'_>, SyntaxError> {
    Locator::parse(self.source.as_ref())
  }

  /// Lazily iterate the ordered patch specs obtained by splitting the
  /// percent-decoded [`Self::selector`] on `&`.
  #[inline]
  pub fn specs(&self) -> impl Iterator<Item = PatchSpec<'_>> {
    self.selector.as_ref().split('&').map(|raw| {
      raw.strip_prefix("optional!").map_or(
        PatchSpec {
          raw,
          optional: false,
          target: raw,
        },
        |target| PatchSpec {
          raw,
          optional: true,
          target,
        },
      )
    })
  }

  /// Lazily iterate the ordered `::` binding parameters and bare flags,
  /// retaining duplicates and raw text while decoding `+` as space and `%XX`
  /// strictly.
  #[inline]
  pub fn params(&self) -> impl Iterator<Item = Result<PatchParam<'s>, SyntaxError>> + '_ {
    let items = self.raw_params.filter(|p| !p.is_empty());
    items
      .into_iter()
      .flat_map(|p| p.split('&'))
      .map(parse_param)
  }

  /// Return the raw undecoded text of the first `hash=...` parameter, if present.
  #[must_use]
  pub fn raw_hash(&self) -> Option<&'s str> {
    let params = self.raw_params?;
    params
      .split('&')
      .find_map(|item| item.strip_prefix("hash="))
  }

  /// Unwrap nested `patch:` sources (and any intermediate `virtual:` wrappers)
  /// inside-out, bounded by [`MAX_PATCH_DEPTH`].
  ///
  /// The returned [`PatchChain::layers`] are ordered from innermost (first
  /// applied) to outermost (`self`, applied last).
  pub fn unwrap_sources(&self) -> Result<PatchChain, SyntaxError> {
    let mut layers = Vec::with_capacity(2);
    layers.push(OwnedPatchLayer {
      source: self.source.as_ref().to_owned(),
      selector: self.selector.as_ref().to_owned(),
      raw_params: self.raw_params.map(str::to_owned),
    });

    let mut current_source = self.source.as_ref().to_owned();
    for _ in 0..MAX_PATCH_DEPTH {
      let locator = Locator::parse(&current_source)?;
      let effective = locator.reference().effective()?;
      if let Some(inner) = effective.patch()? {
        let next_source = inner.source.as_ref().to_owned();
        layers.push(OwnedPatchLayer {
          source: next_source.clone(),
          selector: inner.selector.as_ref().to_owned(),
          raw_params: inner.raw_params.map(str::to_owned),
        });
        current_source = next_source;
      } else {
        layers.reverse();
        return Ok(PatchChain {
          base: current_source,
          layers,
        });
      }
    }
    Err(SyntaxError::new(SyntaxErrorKind::PatchDepthExceeded, 0))
  }
}

/// Parse one `&`-delimited query parameter or flag from `::params`.
fn parse_param(raw: &str) -> Result<PatchParam<'_>, SyntaxError> {
  if let Some((raw_key, raw_val)) = raw.split_once('=') {
    let key = percent_decode(raw_key, true, 0)?;
    let value = percent_decode(raw_val, true, raw_key.len() + 1)?;
    Ok(PatchParam {
      key,
      value: Some(value),
      raw,
    })
  } else {
    let key = percent_decode(raw, true, 0)?;
    Ok(PatchParam {
      key,
      value: None,
      raw,
    })
  }
}

/// Strictly percent-decode `input`, optionally translating `+` to `' '`
/// (enabled only for `::` query bindings).
fn percent_decode(
  input: &str,
  plus_as_space: bool,
  base_offset: usize,
) -> Result<Cow<'_, str>, SyntaxError> {
  let bytes = input.as_bytes();
  let needs_decode = bytes
    .iter()
    .any(|&b| b == b'%' || (plus_as_space && b == b'+'));
  if !needs_decode {
    return Ok(Cow::Borrowed(input));
  }
  let mut out = Vec::with_capacity(bytes.len());
  let mut raw_offsets = Vec::with_capacity(bytes.len());
  let mut i = 0;
  while i < bytes.len() {
    match bytes[i] {
      b'%' => {
        let Some(&hi) = bytes.get(i + 1) else {
          return Err(SyntaxError::new(
            SyntaxErrorKind::InvalidPercentEncoding,
            base_offset + i,
          ));
        };
        let Some(&lo) = bytes.get(i + 2) else {
          return Err(SyntaxError::new(
            SyntaxErrorKind::InvalidPercentEncoding,
            base_offset + i,
          ));
        };
        let (Some(h), Some(l)) = (hex_val(hi), hex_val(lo)) else {
          return Err(SyntaxError::new(
            SyntaxErrorKind::InvalidPercentEncoding,
            base_offset + i,
          ));
        };
        out.push((h << 4) | l);
        raw_offsets.push(i);
        i += 3;
      }
      b'+' if plus_as_space => {
        out.push(b' ');
        raw_offsets.push(i);
        i += 1;
      }
      b => {
        out.push(b);
        raw_offsets.push(i);
        i += 1;
      }
    }
  }
  String::from_utf8(out).map(Cow::Owned).map_err(|err| {
    let bad_pos = err.utf8_error().valid_up_to();
    let rel = raw_offsets.get(bad_pos).copied().unwrap_or(0);
    SyntaxError::new(SyntaxErrorKind::InvalidPercentEncoding, base_offset + rel)
  })
}

/// Convert one ASCII hex digit to its numeric value `0..=15`.
#[inline]
const fn hex_val(b: u8) -> Option<u8> {
  match b {
    b'0'..=b'9' => Some(b - b'0'),
    b'a'..=b'f' => Some(b - b'a' + 10),
    b'A'..=b'F' => Some(b - b'A' + 10),
    _ => None,
  }
}
