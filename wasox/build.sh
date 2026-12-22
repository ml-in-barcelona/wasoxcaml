#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
OX=${OX:?set OX to an OxCaml 5.4.0-ox19 install prefix}
cd "$here"
OPENS=(-open Flambda2_bound_identifiers -open Flambda2_identifiers -open Flambda2_kinds -open Flambda2_numbers -open Flambda2_nominal -open Flambda2_term_basics -open Flambda2_terms)
"$OX/bin/ocamlopt" -g -w +a-4-9-40-41-42-44-45-58-70 -I +compiler-libs "${OPENS[@]}" \
  ocamlcommon.cmxa ocamlfrontend.cmxa ocamloptcomp.cmxa \
  wasox_wasm.ml wasox_wat.ml wasox_decode.ml wasox_runtime.ml wasox_link.ml wasox_emit.ml driver.ml -o wasox.exe
./wasox.exe -env > env.wasm
mkdir -p runtime/_build
./wasox.exe -runtime > runtime/_build/runtime.wat
./wasox.exe -assemble runtime/_build/runtime.wat > runtime/_build/runtime.wasm
./wasox.exe -assemble runtime/stubs.wat > runtime/_build/stubs.wasm
./wasox.exe -assemble runtime/wasi.wat > runtime/_build/wasi.wasm
cp runtime/c/libc.wasm runtime/_build/libc.wasm
lib=$(mktemp -d "$here/runtime/_build/stdlib.XXXXXXXX")
trap 'rm -rf "$lib"' EXIT
src=$OX/lib/ocaml
cp -f "$src"/{camlinternal*,stdlib*,std_exit}.cmi "$lib/"
(cd "$src" && awk -f "$here/../stdlib/expand_module_aliases.awk" stdlib.ml) > "$lib/stdlib.ml"
for name in camlinternalFormatBasics camlinternalAtomic stdlib either sys obj camlinternalLazy \
    lazy seq option pair result bool char uchar list int array bytes string int32 nativeint \
    int64 float buffer set map camlinternalFormat printf printexc fun in_channel out_channel callback \
    atomic mutex condition domain bigarray digest random hashtbl camlinternalOO oo camlinternalMod \
    gc dynarray queue stack weak ephemeron format scanf lexing parsing filename moreLabels effect std_exit; do
  dir=$src
  case "$name" in
    stdlib) unit=stdlib; dir=$lib ;;
    camlinternal*|std_exit) unit=$name ;;
    *) unit=stdlib__${name^} ;;
  esac
  (cd "$dir" && "$here/wasox.exe" -o "$lib/$unit.wasm" -stdlib-unit "$name.ml" "$lib/$unit")
  if [ "$unit" != std_exit ]; then echo "$unit" >> "$lib/order"; fi
done
if [ -d runtime/_build/stdlib ]; then mv runtime/_build/stdlib "$lib/previous"; fi
mv "$lib" runtime/_build/stdlib
rm -rf runtime/_build/stdlib/previous
