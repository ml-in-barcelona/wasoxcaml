#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
OX=${OX:?set OX to an OxCaml 5.4.0-ox19 install prefix}
cd "$here"
OPENS=(-open Flambda2_bound_identifiers -open Flambda2_identifiers -open Flambda2_kinds -open Flambda2_numbers -open Flambda2_nominal -open Flambda2_term_basics -open Flambda2_terms)
"$OX/bin/ocamlopt" -g -w +a-4-9-40-41-42-44-45-58-70 -I +compiler-libs "${OPENS[@]}" \
  ocamlcommon.cmxa ocamlfrontend.cmxa ocamloptcomp.cmxa \
  wasox_runtime.ml wasox_emit.ml driver.ml -o wasox.exe
wasm-as --enable-gc --enable-reference-types --enable-multivalue --enable-exception-handling env.wat -o env.wasm
mkdir -p runtime/_build
./wasox.exe -runtime > runtime/_build/runtime.wat
wasm-as --enable-gc --enable-reference-types --enable-multivalue --enable-simd --enable-bulk-memory \
  --enable-exception-handling runtime/_build/runtime.wat -o runtime/_build/runtime.wasm
