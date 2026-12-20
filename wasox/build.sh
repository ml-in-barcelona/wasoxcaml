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
