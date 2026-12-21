//! Lazy, zero-allocation Yarn `patch:` reference parser, [`PatchDescriptor`],
//! and nested-source unwrapper.
//!
//! Yarn encodes patch references as:
//! `patch:<encoded-source>#<encoded-selector>[::<query-params>]`
//!
//! [`Patch::parse`] strips `::params` before splitting `source#selector` and
//! validates `%XX` + UTF-8 in a single zero-allocation pass. Decoded `source()`
//! and `selector()` strings are computed lazily on demand so inspecting
//! `raw_hash()`, `raw_params()`, `params()`, `base()`, or `specs()` (when the
//! selector has no `%` escapes) performs zero heap allocations.

use crate::ident::bindings::{BindingParam, Bindings};
use crate::ident::decoded_locator::DecodedLocator;
use crate::ident::percent::{percent_decode_with_offset, validate_percent_encoding};
use crate::ident::{Ident, Locator, PatchBase, SyntaxError, SyntaxErrorKind};
use std::borrow::Cow;

/// Maximum nesting depth when unwrapping nested `patch:` sources inside-out.
pub const MAX_PATCH_DEPTH: usize = 32;

/// Lazy, `Copy`, zero-allocation parsed `patch:` reference.
///
/// Use [`Self::raw_hash`], [`Self::raw_params`], [`Self::params`],
/// [`Self::base`], and [`Self::specs`] without allocating; call
/// [`Self::source`] or [`Self::selector`] when decoded strings are needed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Patch<'s> {
  raw_source: &'s str,
  raw_selector: &'s str,
  raw_params: Option<&'s str>,
  source_offset: usize,
  selector_offset: usize,
}

/// Structured target classification of a [`PatchSpec`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum PatchSpecKind<'a> {
  /// Yarn built-in patch (`builtin<name>`), carrying the inner `name`.
  Builtin(&'a str),
  /// Project-root-relative patch path (`~/...`), carrying the path after `~/`.
  ProjectRelative(&'a str),
  /// Locator-relative patch path (e.g. `./fix.patch`, `patches/a.patch`).
  LocatorRelative(&'a str),
}

/// One ordered patch entry inside a decoded [`Patch`] selector.
///
/// Flag prefixes are split at the last `!` (`rsplit_once('!')`), matching
/// Yarn's `visitPatchPath` semantics (e.g. `optional!foo!./a.patch` yields
/// `flags = Some("optional!foo")`, `optional = true`, `target = "./a.patch"`).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct PatchSpec<'a> {
  /// Exact raw spec slice from the decoded selector.
  pub raw: Cow<'a, str>,
  /// All `!`-separated flag prefixes before the final `!`, if any.
  pub flags: Option<Cow<'a, str>>,
  /// Whether any flag prefix is `optional`.
  pub optional: bool,
  /// Target path or `builtin<...>` specifier (with all `...!` prefixes stripped).
  pub target: Cow<'a, str>,
}

impl<'a> PatchSpec<'a> {
  /// Parse one already-decoded `&`-delimited spec slice into a [`PatchSpec`].
  #[inline]
  #[must_use]
  pub fn from_decoded(raw: &'a str) -> Self {
    if let Some((flags, target)) = raw.rsplit_once('!') {
      let optional = flags.split('!').any(|f| f == "optional");
      Self {
        raw: Cow::Borrowed(raw),
        flags: Some(Cow::Borrowed(flags)),
        optional,
        target: Cow::Borrowed(target),
      }
    } else {
      Self {
        raw: Cow::Borrowed(raw),
        flags: None,
        optional: false,
        target: Cow::Borrowed(raw),
      }
    }
  }

  /// Parse one owned decoded spec string into an owned [`PatchSpec<'static>`].
  fn from_owned(raw: String) -> PatchSpec<'static> {
    if let Some((flags, target)) = raw.rsplit_once('!') {
      let optional = flags.split('!').any(|f| f == "optional");
      let flags = flags.to_owned();
      let target = target.to_owned();
      PatchSpec {
        raw: Cow::Owned(raw),
        flags: Some(Cow::Owned(flags)),
        optional,
        target: Cow::Owned(target),
      }
    } else {
      let target = raw.clone();
      PatchSpec {
        raw: Cow::Owned(raw),
        flags: None,
        optional: false,
        target: Cow::Owned(target),
      }
    }
  }

  /// Classify [`Self::target`] as [`PatchSpecKind::Builtin`],
  /// [`PatchSpecKind::ProjectRelative`] (`~/`), or [`PatchSpecKind::LocatorRelative`].
  #[inline]
  #[must_use]
  pub fn kind(&self) -> PatchSpecKind<'_> {
    let target = self.target.as_ref();
    target
      .strip_prefix("builtin<")
      .and_then(|s| s.strip_suffix('>'))
      .map_or_else(
        || {
          target.strip_prefix("~/").map_or(
            PatchSpecKind::LocatorRelative(target),
            PatchSpecKind::ProjectRelative,
          )
        },
        PatchSpecKind::Builtin,
      )
  }

  /// Whether this spec names a Yarn built-in patch (`builtin<...>`).
  #[inline]
  #[must_use]
  pub fn is_builtin(&self) -> bool {
    matches!(self.kind(), PatchSpecKind::Builtin(_))
  }

  /// Extract the inner name of a `builtin<name>` spec, if applicable.
  #[inline]
  #[must_use]
  pub fn builtin_name(&self) -> Option<&str> {
    match self.kind() {
      PatchSpecKind::Builtin(name) => Some(name),
      PatchSpecKind::ProjectRelative(_) | PatchSpecKind::LocatorRelative(_) => None,
    }
  }
}

/// Iterator over the ordered [`PatchSpec`] items of a [`Patch`].
///
/// Performs zero heap allocations when the raw selector contains no `%` escapes.
#[derive(Debug, Clone)]
pub struct PatchSpecs<'s> {
  inner: PatchSpecsInner<'s>,
}

#[derive(Debug, Clone)]
enum PatchSpecsInner<'s> {
  Borrowed(std::str::Split<'s, char>),
  Owned {
    decoded: String,
    pos: usize,
    done: bool,
  },
}

impl<'s> Iterator for PatchSpecs<'s> {
  type Item = PatchSpec<'s>;

  #[inline]
  fn next(&mut self) -> Option<Self::Item> {
    match &mut self.inner {
      PatchSpecsInner::Borrowed(split) => split.next().map(PatchSpec::from_decoded),
      PatchSpecsInner::Owned { decoded, pos, done } => {
        if *done {
          return None;
        }
        let rest = &decoded[*pos..];
        let item = if let Some(rel) = memchr::memchr(b'&', rest.as_bytes()) {
          let slice = &rest[..rel];
          *pos += rel + 1;
          slice.to_owned()
        } else {
          *done = true;
          *pos = decoded.len();
          rest.to_owned()
        };
        Some(PatchSpec::from_owned(item))
      }
    }
  }
}

/// One ordered `::` binding parameter or bare flag from a [`Patch`].
pub type PatchParam<'s> = BindingParam<'s>;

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
  /// Lazily iterate the ordered [`PatchSpec`] items of this layer's decoded selector.
  #[inline]
  pub fn specs(&self) -> impl Iterator<Item = PatchSpec<'_>> {
    self.selector.split('&').map(PatchSpec::from_decoded)
  }

  /// Borrow this layer's `::` [`Bindings`], if present.
  #[inline]
  #[must_use]
  pub fn bindings(&self) -> Option<Bindings<'_>> {
    self.raw_params.as_deref().map(Bindings::new)
  }

  /// Lazily iterate the ordered `::` binding parameters of this layer.
  #[inline]
  pub fn params(&self) -> impl Iterator<Item = Result<PatchParam<'_>, SyntaxError>> {
    self.bindings().into_iter().flat_map(Bindings::params)
  }

  /// Extract and strictly validate the single `locator=` workspace binding of
  /// this layer, if present.
  ///
  /// Enforces that `locator` is not a bare flag, is not duplicated, and decodes
  /// to a strictly valid [`Locator`].
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] on invalid percent-encoding, bare or duplicate
  /// `locator` parameters, or an invalid decoded locator.
  #[inline]
  pub fn workspace_locator(&self) -> Result<Option<DecodedLocator<'_>>, SyntaxError> {
    self.bindings().map_or(Ok(None), Bindings::locator)
  }

  /// Return the raw non-empty value of the first `hash=...` parameter, if present.
  #[inline]
  #[must_use]
  pub fn raw_hash(&self) -> Option<&str> {
    self.bindings()?.raw_hash()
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

  /// Parse [`Self::base`] as a strict [`Locator`], unwrap any leading `virtual:`
  /// wrappers, and strip any trailing `::` archive bindings.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if [`Self::base`] is not a valid [`Locator`] or
  /// contains a malformed or overly deep `virtual:` wrapper.
  #[inline]
  pub fn effective_base_locator(&self) -> Result<Locator<'_>, SyntaxError> {
    let loc = Locator::parse(&self.base)?;
    let eff = loc.reference().effective()?.without_bindings();
    Ok(Locator::new(loc.ident(), eff.as_str()))
  }
}

impl<'s> Patch<'s> {
  /// Lazily parse and validate a `patch:` reference string without allocating.
  ///
  /// Strips `::params` before splitting `source#selector` and validates `%XX`
  /// and UTF-8 for both `source` and `selector` on the stack.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidPatch`] if `raw` does not start with
  /// `patch:`, is missing `#`, or has an empty source or selector, or
  /// [`SyntaxErrorKind::InvalidPercentEncoding`] on malformed `%XX` escapes or
  /// invalid decoded UTF-8.
  #[inline]
  pub fn parse(raw: &'s str) -> Result<Self, SyntaxError> {
    Self::parse_with_offset(raw, 0)
  }

  /// Internal entry point reporting errors relative to `base_offset`.
  pub(crate) fn parse_with_offset(raw: &'s str, base_offset: usize) -> Result<Self, SyntaxError> {
    let Some(body) = raw.strip_prefix("patch:") else {
      return Err(SyntaxError::new(SyntaxErrorKind::InvalidPatch, base_offset));
    };
    let prefix_len = base_offset + "patch:".len();
    let (core, raw_params) = match body.split_once("::") {
      Some((core, params)) => (core, Some(params)),
      None => (body, None),
    };
    let Some(hash) = memchr::memchr(b'#', core.as_bytes()) else {
      return Err(SyntaxError::new(SyntaxErrorKind::InvalidPatch, prefix_len));
    };
    let raw_source = &core[..hash];
    let raw_selector = &core[hash + 1..];
    if raw_source.is_empty() || raw_selector.is_empty() {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidPatch,
        prefix_len + hash,
      ));
    }
    let source_offset = prefix_len;
    let selector_offset = prefix_len + hash + 1;
    validate_percent_encoding(raw_source, source_offset)?;
    validate_percent_encoding(raw_selector, selector_offset)?;
    if has_empty_patch_target(raw_selector) {
      return Err(SyntaxError::new(
        SyntaxErrorKind::InvalidPatch,
        selector_offset,
      ));
    }
    Ok(Self {
      raw_source,
      raw_selector,
      raw_params,
      source_offset,
      selector_offset,
    })
  }

  /// Raw (still percent-encoded) source slice before `#`.
  #[inline]
  #[must_use]
  pub const fn raw_source(self) -> &'s str {
    self.raw_source
  }

  /// Raw (still percent-encoded) selector slice between `#` and `::`.
  #[inline]
  #[must_use]
  pub const fn raw_selector(self) -> &'s str {
    self.raw_selector
  }

  /// Raw parameter string after `::`, if present.
  #[inline]
  #[must_use]
  pub const fn raw_params(self) -> Option<&'s str> {
    self.raw_params
  }

  /// Zero-allocation streaming [`PatchBase`] view of the source, rejecting NUL
  /// bytes (`\0` / `%00`) and stripping any trailing `::` / `%3A%3A` archive
  /// bindings.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidPatch`] if the source contains a NUL
  /// byte or is empty after stripping archive bindings.
  #[inline]
  pub fn base(self) -> Result<PatchBase<'s>, SyntaxError> {
    PatchBase::parse_with_offset(self.raw_source, self.source_offset)
  }

  /// Whether the `npm:` protocol marker inside [`Self::raw_source`] is
  /// percent-encoded (`npm%3A` / `npm%3a`) rather than literal `npm:`.
  #[inline]
  #[must_use]
  pub fn npm_marker_is_encoded(self) -> bool {
    raw_source_has_encoded_npm_marker(self.raw_source)
  }

  /// Lazily percent-decode the source locator or descriptor string.
  ///
  /// Returns `Cow::Borrowed` without allocating when `raw_source` contains no `%`.
  #[inline]
  #[must_use]
  pub fn source(self) -> Cow<'s, str> {
    percent_decode_with_offset(self.raw_source, false, self.source_offset)
      .unwrap_or(Cow::Borrowed(self.raw_source))
  }

  /// Lazily percent-decode the selector string (before splitting on `&`).
  ///
  /// Returns `Cow::Borrowed` without allocating when `raw_selector` contains no `%`.
  #[inline]
  #[must_use]
  pub fn selector(self) -> Cow<'s, str> {
    percent_decode_with_offset(self.raw_selector, false, self.selector_offset)
      .unwrap_or(Cow::Borrowed(self.raw_selector))
  }

  /// Lazily iterate the ordered patch specs from an already-decoded selector
  /// string with zero allocations.
  #[inline]
  pub fn parse_specs(decoded_selector: &str) -> impl Iterator<Item = PatchSpec<'_>> {
    decoded_selector.split('&').map(PatchSpec::from_decoded)
  }

  /// Lazily iterate the ordered patch specs obtained by splitting the
  /// percent-decoded selector on `&`.
  ///
  /// Performs zero heap allocations when [`Self::raw_selector`] contains no `%`.
  /// When the selector contains `%` escapes and you want a single allocation
  /// shared across all specs, call `let sel = patch.selector(); Patch::parse_specs(&sel)`.
  #[inline]
  #[must_use]
  pub fn specs(self) -> PatchSpecs<'s> {
    match self.selector() {
      Cow::Borrowed(sel) => PatchSpecs {
        inner: PatchSpecsInner::Borrowed(sel.split('&')),
      },
      Cow::Owned(decoded) => PatchSpecs {
        inner: PatchSpecsInner::Owned {
          decoded,
          pos: 0,
          done: false,
        },
      },
    }
  }

  /// Typed view of the `::` binding parameters, if present.
  #[inline]
  #[must_use]
  pub const fn bindings(self) -> Option<Bindings<'s>> {
    match self.raw_params {
      Some(params) => Some(Bindings::new(params)),
      None => None,
    }
  }

  /// Lazily iterate the ordered `::` binding parameters and bare flags,
  /// retaining duplicates and raw text while decoding `+` as space and `%XX`
  /// strictly.
  #[inline]
  pub fn params(self) -> impl Iterator<Item = Result<PatchParam<'s>, SyntaxError>> {
    self.bindings().into_iter().flat_map(Bindings::params)
  }

  /// Extract and strictly validate the single `locator=` workspace binding,
  /// if present.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] on invalid percent-encoding, bare or duplicate
  /// `locator` parameters, or an invalid decoded locator.
  #[inline]
  pub fn workspace_locator(self) -> Result<Option<DecodedLocator<'s>>, SyntaxError> {
    self.bindings().map_or(Ok(None), Bindings::locator)
  }

  /// Return the raw undecoded text of the first non-empty `hash=...` parameter.
  ///
  /// Returns `None` when `hash=` is absent or empty.
  #[inline]
  #[must_use]
  pub fn raw_hash(self) -> Option<&'s str> {
    self.bindings()?.raw_hash()
  }

  /// Unwrap any nested `patch:` and `virtual:` layers inside [`Self::base`]
  /// (and strip trailing `::` archive bindings) to return the innermost
  /// effective base [`DecodedLocator`], without collecting [`OwnedPatchLayer`]s.
  ///
  /// Enforces the same [`MAX_PATCH_DEPTH`] total layer budget as
  /// [`Self::unwrap_sources`].
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if any nested source is malformed or exceeds
  /// [`MAX_PATCH_DEPTH`] / [`crate::ident::MAX_VIRTUAL_DEPTH`].
  #[inline]
  pub fn effective_base(self) -> Result<DecodedLocator<'s>, SyntaxError> {
    self
      .base()?
      .effective_locator_with_limit(MAX_PATCH_DEPTH.saturating_sub(1))
  }

  /// Unwrap nested `patch:` sources (and any intermediate `virtual:` wrappers)
  /// inside-out, bounded by [`MAX_PATCH_DEPTH`].
  ///
  /// The returned [`PatchChain::layers`] are ordered from innermost (first
  /// applied) to outermost (`self`, applied last).
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if any nested source is not a valid [`Locator`],
  /// contains a NUL byte, has malformed `virtual:` / `patch:` syntax, or
  /// exceeds [`MAX_PATCH_DEPTH`].
  pub fn unwrap_sources(self) -> Result<PatchChain, SyntaxError> {
    let _ = self.base()?;
    let mut layers = Vec::with_capacity(2);
    let mut current_source = self.source().into_owned();
    layers.push(OwnedPatchLayer {
      source: current_source.clone(),
      selector: self.selector().into_owned(),
      raw_params: self.raw_params.map(str::to_owned),
    });

    for _ in 0..MAX_PATCH_DEPTH {
      let locator = Locator::parse(&current_source)?;
      let effective = locator.reference().effective()?;
      if let Some(inner) = effective.patch()? {
        let _ = inner.base()?;
        let next_source = inner.source().into_owned();
        layers.push(OwnedPatchLayer {
          source: next_source.clone(),
          selector: inner.selector().into_owned(),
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

/// Zero-allocation parsed Yarn patch descriptor supporting both standard
/// `patch:<source>#<selector>[::<params>]` and nested unhashed
/// `patch:patch:...<source>#<selector>` shapes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct PatchDescriptor<'s> {
  nesting_depth: usize,
  patch: Patch<'s>,
}

impl<'s> PatchDescriptor<'s> {
  /// Parse a `patch:` descriptor reference, unwrapping any leading repeated
  /// `patch:` prefixes without inner `#` (up to [`MAX_PATCH_DEPTH`]).
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxErrorKind::InvalidPatch`] if `raw` does not start with
  /// `patch:` or is malformed, [`SyntaxErrorKind::PatchDepthExceeded`] if more
  /// than [`MAX_PATCH_DEPTH`] leading `patch:` prefixes are present, or
  /// [`SyntaxErrorKind::InvalidPercentEncoding`] on malformed `%XX` escapes.
  pub fn parse(raw: &'s str) -> Result<Self, SyntaxError> {
    let mut cur = raw;
    let mut depth = 0usize;
    let mut offset = 0usize;

    while let Some(rest) = cur.strip_prefix("patch:") {
      depth += 1;
      if depth > MAX_PATCH_DEPTH {
        return Err(SyntaxError::new(
          SyntaxErrorKind::PatchDepthExceeded,
          offset,
        ));
      }
      if rest.starts_with("patch:") {
        cur = rest;
        offset += "patch:".len();
      } else {
        let patch = Patch::parse_with_offset(cur, offset)?;
        return Ok(Self {
          nesting_depth: depth,
          patch,
        });
      }
    }

    Err(SyntaxError::new(SyntaxErrorKind::InvalidPatch, 0))
  }

  /// Number of leading `patch:` layers (`1` for `patch:...`, `2` for `patch:patch:...`).
  #[inline]
  #[must_use]
  pub const fn nesting_depth(self) -> usize {
    self.nesting_depth
  }

  /// Underlying [`Patch`] view after unwrapping repeated leading `patch:` prefixes.
  #[inline]
  #[must_use]
  pub const fn patch(self) -> Patch<'s> {
    self.patch
  }

  /// Zero-allocation streaming [`PatchBase`] view of the underlying source.
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if the source contains a NUL byte or is empty
  /// after stripping archive bindings.
  #[inline]
  pub fn base(self) -> Result<PatchBase<'s>, SyntaxError> {
    self.patch.base()
  }

  /// Whether the `npm:` marker in the raw source is percent-encoded (`npm%3A`).
  #[inline]
  #[must_use]
  pub fn npm_marker_is_encoded(self) -> bool {
    self.patch.npm_marker_is_encoded()
  }

  /// Raw (still percent-encoded) source slice before `#`.
  #[inline]
  #[must_use]
  pub const fn raw_source(self) -> &'s str {
    self.patch.raw_source()
  }

  /// Raw (still percent-encoded) selector slice between `#` and `::`.
  #[inline]
  #[must_use]
  pub const fn raw_selector(self) -> &'s str {
    self.patch.raw_selector()
  }

  /// Raw parameter string after `::`, if present.
  #[inline]
  #[must_use]
  pub const fn raw_params(self) -> Option<&'s str> {
    self.patch.raw_params()
  }

  /// Raw non-empty `hash=...` parameter value, if present.
  #[inline]
  #[must_use]
  pub fn raw_hash(self) -> Option<&'s str> {
    self.patch.raw_hash()
  }

  /// Unwrap nested `patch:` sources (and intermediate `virtual:` wrappers)
  /// inside-out, bounded by [`MAX_PATCH_DEPTH`] (accounting for any leading
  /// repeated `patch:` prefixes).
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if any nested source is malformed or exceeds
  /// [`MAX_PATCH_DEPTH`].
  pub fn unwrap_sources(self) -> Result<PatchChain, SyntaxError> {
    let chain = self.patch.unwrap_sources()?;
    if self.nesting_depth.saturating_sub(1) + chain.layers.len() > MAX_PATCH_DEPTH {
      return Err(SyntaxError::new(SyntaxErrorKind::PatchDepthExceeded, 0));
    }
    Ok(chain)
  }

  /// Unwrap all nested `patch:` and `virtual:` layers and strip trailing `::`
  /// archive bindings to return the innermost effective base [`DecodedLocator`].
  ///
  /// Enforces the same [`MAX_PATCH_DEPTH`] total layer budget as
  /// [`Self::unwrap_sources`].
  ///
  /// # Errors
  ///
  /// Returns [`SyntaxError`] if any nested source is malformed or exceeds
  /// [`MAX_PATCH_DEPTH`] / [`crate::ident::MAX_VIRTUAL_DEPTH`].
  #[inline]
  pub fn effective_base(self) -> Result<DecodedLocator<'s>, SyntaxError> {
    let remaining = MAX_PATCH_DEPTH.saturating_sub(self.nesting_depth);
    self.patch.base()?.effective_locator_with_limit(remaining)
  }
}

/// Extract a validated package [`Ident`] from a `node_modules/` path key
/// (e.g. `"node_modules/@scope/pkg"`, `"a/node_modules/lodash"`, or
/// `"node_modules/@scope/pkg/subpath"`), or from a bare valid ident key.
///
/// Returns `None` if no valid package ident can be extracted.
#[must_use]
pub fn package_name_from_key(key: &str) -> Option<Ident<'_>> {
  let tail = if let Some((_, after)) = key.rsplit_once("/node_modules/") {
    after
  } else if let Some(after) = key.strip_prefix("node_modules/") {
    after
  } else {
    return Ident::parse(key).ok();
  };

  if tail.is_empty() {
    return None;
  }

  let candidate = if tail.starts_with('@') {
    let slash1 = memchr::memchr(b'/', tail.as_bytes())?;
    let rest = &tail[slash1 + 1..];
    memchr::memchr(b'/', rest.as_bytes()).map_or(tail, |slash2| &tail[..slash1 + 1 + slash2])
  } else {
    memchr::memchr(b'/', tail.as_bytes()).map_or(tail, |slash| &tail[..slash])
  };

  Ident::parse(candidate).ok()
}

/// Return `true` if any `&`-delimited spec in `raw_selector` is empty or ends
/// with a `!` flag prefix and an empty target path (zero allocations).
fn has_empty_patch_target(raw_selector: &str) -> bool {
  let bytes = raw_selector.as_bytes();
  let mut i = 0;
  let mut target_len = 0usize;
  while i < bytes.len() {
    let (decoded, step) = if bytes[i] == b'%' && i + 2 < bytes.len() {
      crate::ident::percent::decode_hex_pair(bytes[i + 1], bytes[i + 2])
        .map_or((bytes[i], 1), |b| (b, 3))
    } else {
      (bytes[i], 1)
    };
    if decoded == b'&' {
      if target_len == 0 {
        return true;
      }
      target_len = 0;
    } else if decoded == b'!' {
      target_len = 0;
    } else {
      target_len += 1;
    }
    i += step;
  }
  target_len == 0
}

/// Return `true` if the locator reference inside `raw_source` starts with a
/// percent-encoded `npm%3A` / `npm%3a` protocol marker (e.g. `pkg@npm%3A1.0.0`,
/// `@scope/pkg%40npm%3A1.0.0`), without false-matching `npm%3A` inside other
/// protocols' URLs or paths.
#[inline]
fn raw_source_has_encoded_npm_marker(raw_source: &str) -> bool {
  let Some(after_at) = slice_after_locator_at(raw_source) else {
    return false;
  };
  starts_with_encoded_npm(after_at)
}

/// Locate the reference slice immediately after the package-level `@` (or `%40`)
/// separator in a possibly percent-encoded locator string.
fn slice_after_locator_at(raw: &str) -> Option<&str> {
  let bytes = raw.as_bytes();
  let mut i = if raw.starts_with('@') {
    find_encoded_slash(bytes, 1)?
  } else if starts_with_hex(bytes, 0, b'4', b'0') {
    find_encoded_slash(bytes, 3)?
  } else {
    0
  };
  while i < bytes.len() {
    if bytes[i] == b'@' {
      return Some(&raw[i + 1..]);
    }
    if starts_with_hex(bytes, i, b'4', b'0') {
      return Some(&raw[i + 3..]);
    }
    i += 1;
  }
  None
}

/// Find the byte offset immediately after the first literal `/` or `%2F`/`%2f`.
fn find_encoded_slash(bytes: &[u8], mut i: usize) -> Option<usize> {
  while i < bytes.len() {
    if bytes[i] == b'/' {
      return Some(i + 1);
    }
    if starts_with_hex(bytes, i, b'2', b'F') {
      return Some(i + 3);
    }
    i += 1;
  }
  None
}

/// Check whether `bytes[i..]` begins with `%<hi><lo>` (case-insensitive hex).
#[inline]
fn starts_with_hex(bytes: &[u8], i: usize, hi: u8, lo: u8) -> bool {
  i + 2 < bytes.len()
    && bytes[i] == b'%'
    && bytes[i + 1].eq_ignore_ascii_case(&hi)
    && bytes[i + 2].eq_ignore_ascii_case(&lo)
}

/// Check whether `s` begins with `npm%3A` / `npm%3a`.
#[inline]
fn starts_with_encoded_npm(s: &str) -> bool {
  let b = s.as_bytes();
  b.len() >= 6 && &b[..4] == b"npm%" && b[4] == b'3' && matches!(b[5], b'A' | b'a')
}
