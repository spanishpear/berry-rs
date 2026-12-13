#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
# The local addon must not be loaded against different Node/V8 headers.
CXX="${CXX:-g++}"
[[ "$(uname -s)" == Linux && "$(uname -m)" == x86_64 ]] ||
  { echo "This experiment supports only Linux x86-64." >&2; exit 1; }
[[ "$(node --version)" == v24.24.0 ]] ||
  { echo "This experiment requires Node v24.24.0." >&2; exit 1; }
if [[ -z "${NODE_HEADERS:-}" ]]; then
  # The build works offline when NODE_HEADERS is already set. Otherwise
  # only fetch the upstream exact-version tarball and verify its fixed digest.
  header_dir="$(mktemp -d)"
  trap 'rm -rf -- "$header_dir"' EXIT
  archive="$header_dir/headers.tar.xz"
  curl --fail --silent --show-error --location --retry 2 \
    https://nodejs.org/dist/v24.24.0/node-v24.24.0-headers.tar.xz -o "$archive"
  printf '%s  %s\n' d1457d79ca67a0ecdeaf4b3b08bbdc4a077762a0bfc1aec92162bc131ac2804d "$archive" |
    sha256sum --check --status
  tar -xJf "$archive" -C "$header_dir"
  NODE_HEADERS="$header_dir/node-v24.24.0/include/node"
fi
for definition in 'MAJOR 24' 'MINOR 24' 'PATCH 0'; do
  read -r part number <<<"$definition"
  grep -qxE "#define[[:space:]]+NODE_${part}_VERSION[[:space:]]+$number" "$NODE_HEADERS/node_version.h" ||
    { echo "Node header version does not match v24.24.0." >&2; exit 1; }
done
mkdir -p build
RUSTFLAGS="-Ctarget-cpu=x86-64" cargo build --locked --release --target-dir build
"$CXX" -std=c++20 -O3 -DNDEBUG -march=x86-64 -fPIC -shared \
  -I "$NODE_HEADERS" renderer.cc build/release/libberry_v8_research.a \
  -Wl,--exclude-libs,ALL -lpthread -ldl -lm -o build/berry-v8-research.node
