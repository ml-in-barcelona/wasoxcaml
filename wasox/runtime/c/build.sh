#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
version=35.0
case "$(uname -s)-$(uname -m)" in
  Linux-x86_64) host=x86_64-linux sha=92848e3c1e3ba924d88489232ab916af7e7ff143ae9dd5f0e437ee0ba4e88d72 ;;
  Linux-aarch64) host=arm64-linux sha=9f80f1cf1a9fcbcd205a9ac1f0a73b3e979b1f21a91838969429a4fd6401c76d ;;
  Darwin-arm64) host=arm64-macos sha=257b6c4cf1fa06006418c59e7c53a5ccf7d7020a8f18698ddef5550c17db3109 ;;
  Darwin-x86_64) host=x86_64-macos sha=6499bc021cfe4d9130505ea54e3fa2334c994db8839051fb400eefbbe55f3b52 ;;
  *) echo "no wasi-sdk $version build for $(uname -s)-$(uname -m)" >&2; exit 2 ;;
esac
cache=${WASI_SDK_CACHE:-$here/../_build}
sdk=$cache/wasi-sdk-$version-$host
if [ ! -x "$sdk/bin/clang" ]; then
  mkdir -p "$cache"
  archive=$cache/wasi-sdk-$version-$host.tar.gz
  curl -fL --retry 3 -o "$archive" \
    "https://github.com/WebAssembly/wasi-sdk/releases/download/wasi-sdk-${version%.0}/wasi-sdk-$version-$host.tar.gz"
  if command -v sha256sum > /dev/null; then echo "$sha  $archive" | sha256sum -c -
  else echo "$sha  $archive" | shasum -a 256 -c -; fi
  tar -xzf "$archive" -C "$cache"
  rm "$archive"
fi
"$sdk/bin/clang" --target=wasm32-wasip1 -O2 -nostartfiles -Wl,--no-entry -Wl,--strip-all \
  -o "$here/libc.wasm" "$here/libc.c"
echo "wasi-sdk $version" > "$here/libc.wasm.version"
