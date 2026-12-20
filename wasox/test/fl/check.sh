#!/usr/bin/env bash
set -uo pipefail
here=$(cd "$(dirname "$0")" && pwd)
OX=${OX:?set OX to an OxCaml 5.4.0-ox19 install prefix}
NODE=${NODE:-node}
out=${OUT:-$here/../_build/fl}
mkdir -p "$out"
cp "$here/../../wasox_wasm.ml" "$here/../../wasox_link.ml" "$here/../../wasox_runtime.ml" "$here/../../wasox_emit.ml" "$here/fl.ml" "$out/"
OPENS=(-open Flambda2_bound_identifiers -open Flambda2_identifiers -open Flambda2_kinds -open Flambda2_numbers -open Flambda2_nominal -open Flambda2_term_basics -open Flambda2_terms)
(cd "$out" && "$OX/bin/ocamlopt" -g -w +a-4-9-40-41-42-44-45-58-70 -I +compiler-libs "${OPENS[@]}" \
  ocamlcommon.cmxa ocamlfrontend.cmxa ocamloptcomp.cmxa wasox_wasm.ml wasox_link.ml wasox_runtime.ml wasox_emit.ml fl.ml -o fl.exe \
  && ./fl.exe "$here/frame.fl" .) > "$out/build.log" 2>&1 || { echo "fl: build failed (see $out/build.log)"; exit 1; }
FEATURES=(--enable-gc --enable-reference-types --enable-tail-call --enable-multivalue --enable-simd --enable-bulk-memory --enable-nontrapping-float-to-int --enable-sign-ext --enable-exception-handling)
fail=0
for exp in "$out"/*.expected; do
  name=$(basename "$exp" .expected)
  for m in raw opt; do
    if [ $m = raw ]; then wasm-as "${FEATURES[@]}" "$out/$name.wat" -o "$out/$name.$m.wasm"
    else wasm-opt "${FEATURES[@]}" -O2 "$out/$name.wat" -o "$out/$name.$m.wasm"; fi > "$out/$name.$m.log" 2>&1 \
      || { echo "$name $m: wasm build failed (see $out/$name.$m.log)"; fail=1; continue; }
    got=$(timeout 20 "$NODE" "$here/../../run.mjs" "$out/$name.$m.wasm" 2>&1)
    if [ "$(cat "$exp")" = "$got" ]; then echo "$name $m: ok"; else
      echo "$name $m: DIFFERENT"; echo "  expected: $(cat "$exp")"; echo "  got:      $got" | head -5; fail=1; fi
  done
done
exit $fail
