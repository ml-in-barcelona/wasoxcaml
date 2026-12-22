#!/usr/bin/env bash
set -euo pipefail
version=35.0
sha256=92848e3c1e3ba924d88489232ab916af7e7ff143ae9dd5f0e437ee0ba4e88d72
here=$(cd "$(dirname "$0")" && pwd)
cache=${XDG_CACHE_HOME:-$HOME/.cache}/wasox
sdk=$cache/wasi-sdk-$version-x86_64-linux
if [ ! -x "$sdk/bin/clang" ]; then
  mkdir -p "$cache"
  archive=$(mktemp "$cache/wasi-sdk.XXXXXXXX")
  trap 'rm -f "$archive"' EXIT
  curl -fsSL -o "$archive" \
    "https://github.com/WebAssembly/wasi-sdk/releases/download/wasi-sdk-${version%.0}/wasi-sdk-$version-x86_64-linux.tar.gz"
  echo "$sha256  $archive" | sha256sum -c --quiet -
  tar -xzf "$archive" -C "$cache"
fi
"$sdk/bin/clang" --target=wasm32-wasip1 -O2 -nostartfiles -Wl,--no-entry -Wl,--gc-sections \
  -Wl,--no-stack-first -Wl,--global-base=1024 -Wl,--strip-all "$here/libc.c" -o "$here/libc.wasm.tmp"
mv "$here/libc.wasm.tmp" "$here/libc.wasm"
echo "wasi-sdk $version x86_64-linux sha256:$sha256" > "$here/libc.wasm.version"
