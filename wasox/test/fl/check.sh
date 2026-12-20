#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
OX=${OX:?set OX to an OxCaml 5.4.0-ox19 install prefix}
NODE=${NODE:-node}
out=${OUT:-$here/../_build/fl}
mkdir -p "$out"
cp "$here/../../"{wasox_wasm,wasox_wat,wasox_decode,wasox_runtime,wasox_link,wasox_emit}.ml "$here/fl.ml" "$out/"
OPENS=(-open Flambda2_bound_identifiers -open Flambda2_identifiers -open Flambda2_kinds -open Flambda2_numbers -open Flambda2_nominal -open Flambda2_term_basics -open Flambda2_terms)
(cd "$out" && "$OX/bin/ocamlopt" -g -w +a-4-9-40-41-42-44-45-58-70 -I +compiler-libs "${OPENS[@]}" \
  ocamlcommon.cmxa ocamlfrontend.cmxa ocamloptcomp.cmxa wasox_wasm.ml wasox_wat.ml wasox_decode.ml wasox_runtime.ml wasox_link.ml wasox_emit.ml fl.ml -o fl.exe) \
  > "$out/build.log" 2>&1 || { cat "$out/build.log" >&2; exit 1; }
cases=$("$out/fl.exe" "$here/frame.fl" "$out" 2>> "$out/build.log") || { cat "$out/build.log" >&2; exit 1; }
[[ -n "$cases" ]] || { echo 'fl: no cases generated' >&2; exit 1; }

check() {
  local mode=$1
  shift
  local prefix="$out/$name.$mode"
  timeout 20 "$NODE" "$@" > "$prefix.stdout" 2> "$prefix.stderr" || {
    echo "$name $mode: execution failed (exit $?)" >&2
    cat "$prefix.stderr" >&2
    exit 1
  }
  diff -u "$out/$name.expected" "$prefix.stdout"
  diff -u /dev/null "$prefix.stderr"
  echo "$name $mode: ok"
}

while IFS= read -r name; do
  check raw "$here/../../run.mjs" "$out/$name.raw.wasm"
  "$here/../../runtime/link.sh" "$out/$name.raw.wasm" "$out/$name.js"
  check linked "$out/$name.js"
done <<< "$cases"
