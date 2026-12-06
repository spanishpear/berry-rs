//! Allocation-free range syntax validation for workspace selector classification.
//!
//! This checks the range grammar, not satisfiability or version normalization.
//! Whitespace follows [`str::split_whitespace`]; version identifiers are ASCII.

/// Validate disjunctions of comparator sets, including empty sets and hyphen ranges.
#[must_use]
pub fn is_valid_range(s: &str) -> bool {
  s.split("||").all(is_valid_set)
}

fn is_valid_set(s: &str) -> bool {
  let mut words = s.split_whitespace();
  let mut hyphen = words.clone();
  if let (Some(left), Some("-")) = (hyphen.next(), hyphen.next()) {
    return is_valid_partial(left)
      && hyphen.next().is_some_and(is_valid_partial)
      && hyphen.next().is_none();
  }

  while let Some(word) = words.next() {
    let partial = ["<=", ">=", "~>", "<", ">", "=", "~", "^"]
      .into_iter()
      .find_map(|operator| word.strip_prefix(operator))
      .map_or(word, |rest| rest);
    let partial = if partial.is_empty() {
      let Some(next) = words.next() else {
        return false;
      };
      next
    } else {
      partial
    };
    if !is_valid_partial(partial) {
      return false;
    }
  }
  true
}

fn is_valid_partial(s: &str) -> bool {
  let s = s.strip_prefix(['v', 'V']).map_or(s, |rest| rest);
  let (version, build) = s
    .split_once('+')
    .map_or((s, None), |(version, build)| (version, Some(build)));
  let (core, prerelease) = version
    .split_once('-')
    .map_or((version, None), |(core, prerelease)| {
      (core, Some(prerelease))
    });

  let mut components = 0;
  let mut numeric = true;
  for component in core.split('.') {
    components += 1;
    if components > 3 {
      return false;
    }
    if matches!(component, "x" | "X" | "*") {
      numeric = false;
    } else if !is_integer(component) {
      return false;
    }
  }
  if (prerelease.is_some() || build.is_some()) && (components != 3 || !numeric) {
    return false;
  }
  prerelease.is_none_or(|value| is_valid_identifiers(value, true))
    && build.is_none_or(|value| is_valid_identifiers(value, false))
}

fn is_integer(s: &str) -> bool {
  !s.is_empty()
    && (s.len() == 1 || !s.starts_with('0'))
    && s.bytes().all(|byte| byte.is_ascii_digit())
}

fn is_valid_identifiers(s: &str, prerelease: bool) -> bool {
  s.split('.').all(|identifier| {
    !identifier.is_empty()
      && identifier
        .bytes()
        .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')
      && (!prerelease
        || !identifier.bytes().all(|byte| byte.is_ascii_digit())
        || is_integer(identifier))
  })
}

#[cfg(test)]
mod tests {
  use super::is_valid_range;

  #[test]
  fn empty_sets_and_disjunctions() {
    for range in [
      "",
      " \t\r\n",
      "||",
      "||||",
      " || || ",
      "1||2",
      "1 || >=2 <3",
      "||1",
      "1||",
      "1||||2",
      "1 || \t || 2",
      "1 - 2 || ^3 || ~> 4.5",
    ] {
      assert!(is_valid_range(range), "{range:?}");
    }
    for range in [
      "|",
      "|||",
      "1|2",
      "1|||2",
      "1 || invalid",
      "invalid ||",
      "|| invalid",
      "1 || ^",
      "1 && 2",
      "1, 2",
    ] {
      assert!(!is_valid_range(range), "{range:?}");
    }
  }

  #[test]
  fn partials_and_wildcards() {
    for prefix in ["", "v", "V"] {
      for partial in [
        "0", "1", "12", "0.0", "1.2", "0.0.0", "1.2.3", "x", "X", "*", "1.x", "1.X", "1.*",
        "1.2.x", "1.2.X", "1.2.*", "x.x", "X.*.x", "*.1.2", "1.x.2", "x.0.0",
      ] {
        let range = format!("{prefix}{partial}");
        assert!(is_valid_range(&range), "{range:?}");
      }
    }
    for range in [
      ".", "1.", ".1", "1..2", "1.2.", "1.2.3.", "1.2.3.4", "01", "00", "01.2.3", "1.02.3",
      "1.2.03", "v01", "v", "V", "vv1", "vV1", "v 1", "V\t1", "1.v2", "1x", "xx", "**", "1.2x",
      "1.2.3x", "-1", "+1", "1e2",
    ] {
      assert!(!is_valid_range(range), "{range:?}");
    }
  }

  #[test]
  fn operators_allow_whitespace_before_the_partial() {
    for operator in ["<", "<=", ">", ">=", "=", "~", "~>", "^", ""] {
      for whitespace in ["", " ", "\t", "\r\n", "\u{a0}", "\u{2003}"] {
        for partial in ["1", "v1.2", "V1.2.3", "*", "1.x", "1.2.3-rc.1+001"] {
          let range = format!(" {operator}{whitespace}{partial} ");
          assert!(is_valid_range(&range), "{range:?}");
        }
      }
    }
    for range in [
      "<",
      "<=",
      ">",
      ">=",
      "=",
      "~",
      "~>",
      "^",
      "> \t",
      "==1",
      "=>1",
      "=<1",
      ">>1",
      "<<1",
      "^^1",
      "~~1",
      "~>=1",
      "^=1",
      "< =1",
      "> =1",
      "~ >1",
      ">= <2",
      ">=1.2.3<2",
      "1.2.3^2",
      "1.2.3~2",
      "1.2.3=2",
    ] {
      assert!(!is_valid_range(range), "{range:?}");
    }
  }

  #[test]
  fn comparator_sets_require_whitespace_but_not_satisfiability() {
    for range in [
      "1 2",
      ">= 1.2.3 < 2.0.0",
      ">=1\t<2",
      ">=1\r\n<2",
      ">2 <1",
      "^ 1.2 ~ 1.3 = 1.3.4",
      "* x X",
      "1.2.3-alpha+build 1.2.3",
    ] {
      assert!(is_valid_range(range), "{range:?}");
    }
    for range in [">=1 < ", "1 ^", "1 2 nonsense", "1 2 >= || 3"] {
      assert!(!is_valid_range(range), "{range:?}");
    }
  }

  #[test]
  fn hyphen_ranges_require_exactly_two_partials() {
    for range in [
      "1 - 2",
      "  v1.2 - V3.4.5  ",
      "1\t-\n2",
      "1 \t - \r\n 2",
      "x - *",
      "1.2.x - 3.X",
      "1.2.3-alpha.1+001 - 2.0.0-beta+build",
      "2 - 1",
      "1.2.3-- - 2.0.0+-",
    ] {
      assert!(is_valid_range(range), "{range:?}");
    }
    for range in [
      "-",
      "1 -",
      "- 2",
      "1-2",
      "1 -2",
      "1- 2",
      "1 - - 2",
      "1 - 2 - 3",
      "1 - 2 3",
      "1 2 - 3",
      ">=1 - 2",
      "1 - <2",
      "^ 1 - 2",
      "1 - 2 <3",
      "01 - 2",
      "1 - 2.03",
      "1 - 2.0.0-01",
    ] {
      assert!(!is_valid_range(range), "{range:?}");
    }
  }

  #[test]
  fn qualifiers_use_nonempty_ascii_identifiers() {
    for range in [
      "1.2.3-0",
      "1.2.3-alpha",
      "1.2.3-alpha.0.rc-1",
      "1.2.3-01a",
      "1.2.3-01-",
      "1.2.3--",
      "1.2.3---.a-b",
      "1.2.3+0",
      "1.2.3+001.02.000",
      "1.2.3+-",
      "1.2.3+build-alpha",
      "1.2.3-alpha.1+build.001",
      "v1.2.3-ABC-xyz.012a+BUILD.000",
      "1.2.3-2.0.0",
    ] {
      assert!(is_valid_range(range), "{range:?}");
    }
    for range in [
      "1.2.3-",
      "1.2.3+",
      "1.2.3-+build",
      "1.2.3-alpha+",
      "1.2.3-.alpha",
      "1.2.3-alpha.",
      "1.2.3-alpha..beta",
      "1.2.3+.build",
      "1.2.3+build.",
      "1.2.3+build..other",
      "1.2.3+build+other",
      "1.2.3-alpha+build+other",
      "1.2.3-01",
      "1.2.3-00",
      "1.2.3-alpha.01",
      "1.2.3-01.alpha",
      "1.2.3-01+build",
      "1.2.3-alpha_beta",
      "1.2.3+build_meta",
      "1.2.3-*",
      "1.2.3+*",
      "1.2.3-é",
      "1.2.3+β",
      "1.2.3-a/b",
      "1.2.3-a\\b",
      "1.2.3-a\u{200b}b",
    ] {
      assert!(!is_valid_range(range), "{range:?}");
    }
  }

  #[test]
  fn qualifiers_require_three_numeric_components() {
    for partial in [
      "1", "1.2", "*", "x", "X", "1.x", "*.2", "1.2.x", "1.*.3", "X.2.3", "x.x.x", "1.2.3.4",
    ] {
      for qualifier in ["-alpha", "+build", "-alpha+build"] {
        let range = format!("{partial}{qualifier}");
        assert!(!is_valid_range(&range), "{range:?}");
      }
    }
  }

  #[test]
  fn paths_protocols_and_non_ascii_versions_are_not_ranges() {
    for range in [
      "packages/app",
      "./app",
      "../app",
      "/app",
      ".",
      "..",
      "app",
      "packages\\app",
      "workspace:*",
      "npm:^1",
      "file:1.2.3",
      "latest",
      "next",
      "١.2.3",
      "1.２.3",
      "1.2.３",
      "💡",
      "\0",
      "1.2.3\0",
      "\u{200b}1.2.3",
      "1.2.3\u{200b}",
    ] {
      assert!(!is_valid_range(range), "{range:?}");
    }
  }

  #[test]
  fn numeric_components_have_no_machine_integer_limit() {
    let digits = "9".repeat(16_384);
    let range = format!("{digits}.{digits}.{digits}-{digits}+{digits}");
    assert!(is_valid_range(&range));
    assert!(!is_valid_range(&format!("0{digits}")));
    assert!(!is_valid_range(&format!("1.2.3-0{digits}")));
    assert!(is_valid_range(&format!("1.2.3+0{digits}")));
  }

  #[test]
  fn long_sets_and_disjunctions_do_not_need_recursion() {
    let set = ">=1 <2 ".repeat(4_096);
    assert!(is_valid_range(&set));
    assert!(!is_valid_range(&format!("{set}invalid")));
    let disjunction = "1 - 2 || ".repeat(4_096);
    assert!(is_valid_range(&disjunction));
    assert!(!is_valid_range(&format!("{disjunction}invalid")));
  }
}
