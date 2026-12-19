#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
OX=${OX:?set OX to an OxCaml 5.4.0-ox19 install prefix}
NODE=${NODE:-node}
out=${OUT:-$here/_build}
mkdir -p "$out"
competitor=yes
minimum=0
if [ "${1:-}" = --no-competitor ]; then competitor=no; shift; fi
if [ "${1:-}" = --full ]; then
  shift
  minimum=68
  if [ "$competitor" = yes ]; then minimum=120; fi
  if [ -n "${WASOX_REFERENCE:-}" ]; then minimum=$((minimum + 45)); fi
  set -- arrlen:8 clos:7 exc:7 f32array:7 farray:1048576 fib floatloop:1000 i32array:7 \
    i64array:1048576 i8array:7 lastarg:3 local:17 mixed:1000 mixedall:7 mixedimm:6 obj:5 \
    objarr:5 objcb:0 objcb:1 objfield:5 objmixed:5 ornull:7 recstatic:7 rtexn:0 rtexn:3 \
    rtexn:4 strings:6 tags:7 units/basic:5 units/xbench:1000 units/xclos:7 mixed:0 \
    bytes input:0 input:1 marshal output boundary domain digest units/copy:7 "$@"
fi
if [ "$#" = 0 ]; then set -- floatloop:1000 rtexn:3; fi
(
  mkdir -p "$out/add"
  cd "$out/add"
  cat "$here/prelude.ml" > add.ml
  echo 'let add a b = a + b' >> add.ml
  "$here/../wasoxc" add.ml wasox/add.wasm
  if [ -n "${WASOX_REFERENCE:-}" ]; then "$WASOX_REFERENCE/wasoxc" add.ml old/add.wasm; fi
  OX='' JSOO_WASM_SRC='' "$NODE" --input-type=module - "$here/../runtime/link.sh" <<'JS'
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { readFileSync } from 'node:fs';
const unit = new WebAssembly.Module(readFileSync('wasox/add.wasm'));
const { name } = WebAssembly.Module.exports(unit).find(e => /^camlAdd__add_.*_code$/.test(e.name));
execFileSync(process.argv[2], ['--export', name, '-o', 'add.wasm', 'wasox/add.wasm'],
  {env: {...process.env, WASOX_REPORT: 'link.json'}});
if (process.env.WASOX_REFERENCE) {
  execFileSync(`${process.env.WASOX_REFERENCE}/runtime/link.sh`,
    ['--export', name, '-o', 'reference.wasm', 'old/add.wasm']);
  const ref = await WebAssembly.instantiate(readFileSync('reference.wasm'));
  ref.instance.exports._initialize();
  assert.deepEqual(ref.instance.exports[name](14n, 28n, null), [42n, null]);
}
const bytes = readFileSync('add.wasm');
const { module, instance } = await WebAssembly.instantiate(bytes);
assert.deepEqual(WebAssembly.Module.imports(module), []);
assert.deepEqual(Object.keys(instance.exports).sort(), ['_initialize', name]);
assert.doesNotMatch(execFileSync('wasm-dis', ['add.wasm'], { encoding: 'utf8' }), /\(memory\b/);
assert.ok(bytes.length < 256, `add grew to ${bytes.length} bytes`);
instance.exports._initialize();
assert.deepEqual(instance.exports[name](14n, 28n, null), [42n, null]);
console.log(`add: ok (${bytes.length} bytes, no imports or memory)`);
JS
)
if [ "$minimum" != 0 ]; then
  (
    mkdir -p "$out/contract"
    cd "$out/contract"
    for op in missing_primitive caml_int_of_string wasox_arg; do
      printf '(module (import "env" "%s" (func (param i32) (result i32)))
        (func (export "Caller.init"))
        (func (export "use") (result i32) (call 0 (i32.const 7))))' "$op" |
        wasm-as - -o caller.wasm
      "$here/../runtime/link.sh" -o dead.wasm caller.wasm
      if "$here/../runtime/link.sh" --export use -o dead.wasm caller.wasm 2> error; then
        echo "accepted invalid import $op" >&2; exit 1
      fi
      grep -F 'caller.wasm' error | grep -F "$op" | grep -F '(param i32) (result i32)'
      "$NODE" -e 'new WebAssembly.Instance(new WebAssembly.Module(require("fs").readFileSync("dead.wasm"))).exports._initialize()'
    done
  )
fi
capture() {
  local prefix=$1 status=0
  shift
  WASOX_ARG=$arg "$@" > "$prefix.stdout" 2> "$prefix.stderr" || status=$?
  echo "$status" > "$prefix.status"
  if [ "$status" != "$expected" ]; then
    cat "$prefix.stderr" >&2
    echo "$prefix: expected exit $expected, got $status" >&2
    exit 1
  fi
  if [ -s native.stdout ] && [ -s native.stderr ]; then
    status=0
    WASOX_ARG=$arg "$@" > "$prefix.order" 2>&1 || status=$?
    [ "$status" = "$expected" ]
  fi
}
tests=()
for t in "$@"; do [ -d "$here/${t%%:*}" ] && tests+=("-opaque $t"); tests+=("$t"); done
native_only=" tags i32array f32array i8array "
runtime_only=" strings recstatic objcb rtexn "
rt_only=" obj objarr objmixed lastarg bytes input marshal output boundary domain digest units/copy "
count=0
for t in "${tests[@]}"; do
  opaque=; [[ $t == "-opaque "* ]] && { opaque=-opaque; t=${t#-opaque }; }
  name=${t%%:*} arg=${t#*:}; [ "$arg" = "$t" ] && arg=0
  builds="wasox sep lj rt"
  [[ $native_only == *" $name "* ]] && builds="wasox rt"
  [[ $runtime_only == *" $name "* ]] && builds="sep lj rt"
  [[ $rt_only == *" $name "* ]] && builds="rt"
  [ "$t" = mixed:0 ] && builds="rt"
  if [ "$competitor" = no ]; then builds=${builds/sep lj /}; fi
  if [ -n "${WASOX_REFERENCE:-}" ]; then builds+=" reference"; fi
  expected=0
  case "$name:$arg" in mixed:0|objcb:[1-9]*|objcb:-*|obj:*|rtexn:3|boundary:*) expected=2;; esac
  d=$out/$name$opaque; mkdir -p "$d"
  src=$here units=$name
  [ -d "$here/$name" ] && { src=$here/$name units=$(cat "$src/order") name=${name##*/}$opaque; }
  srcs=() wasms=()
  for u in $units; do
    cat "$here/prelude.ml" "$src/$u.ml" > "$d/$u.ml"; srcs+=("$u.ml"); wasms+=("wasox/$u.wasm")
  done
  if [ "$name" = input ]; then printf 'ZZZ\n' > "$d/sample.txt"; fi
  (cd "$d" && "$OX/bin/ocamlopt" -O3 $opaque "${srcs[@]}" "$here/stubs.c" -o native.exe) > "$d/native.log" 2>&1 \
    || { cat "$d/native.log"; exit 1; }
  (cd "$d" && for u in $units; do "$here/../wasoxc" $opaque "$u.ml" "wasox/$u.wasm" || exit; done) > "$d/wasm.log" 2>&1 \
    || { cat "$d/wasm.log"; exit 1; }
  (cd "$d" && WASOX_REPORT=link.json "$here/../runtime/link.sh" "${wasms[@]}" "rt/$name.js") > "$d/rt.log" 2>&1 \
    || { cat "$d/rt.log"; exit 1; }
  if [ -n "${WASOX_REFERENCE:-}" ]; then
    (cd "$d" && for u in $units; do "$WASOX_REFERENCE/wasoxc" $opaque "$u.ml" "old/$u.wasm" || exit; done &&
      "$WASOX_REFERENCE/runtime/link.sh" "${wasms[@]/#wasox/old}" "reference/$name.js") > "$d/ref.log" 2>&1 \
      || { cat "$d/ref.log"; exit 1; }
  fi
  "$NODE" --input-type=module - "$d/rt" "$name" <<'JS'
import assert from 'node:assert/strict';
import { readFileSync, readdirSync, writeFileSync } from 'node:fs';
import { execFileSync } from 'node:child_process';
const [, , rt, name] = process.argv;
const dir = `${rt}/${name}.assets`;
assert.deepEqual(readdirSync(dir), ['code.wasm']);
const code = readFileSync(`${dir}/code.wasm`);
const bytes = code.length + readFileSync(`${rt}/${name}.js`).length;
const reportPath = `${rt}/../link.json`;
const report = JSON.parse(readFileSync(reportPath));
assert.equal(report.jsBytes + report.wasmBytes, bytes);
const wat = execFileSync('wasm-dis', [`${dir}/code.wasm`], { encoding: 'utf8' });
report.initialPages = [...wat.matchAll(/^ \(memory \$\S+ (\d+)/gm)].reduce((n, m) => n + Number(m[1]), 0);
report.canGrow = wat.includes('memory.grow');
writeFileSync(reportPath, JSON.stringify(report, null, 2) + '\n');
const limit = { floatloop: 1024, rtexn: 16384 }[name];
if (limit) assert.ok(bytes < limit, `${name} bundle grew to ${bytes} bytes`);
if (limit || name === 'mixed') console.log(`${name}: ${code.length} Wasm, ${bytes} bytes total`);
if (name === 'floatloop') {
  const module = new WebAssembly.Module(code);
  assert.deepEqual(WebAssembly.Module.imports(module).map(i => `${i.module}.${i.name}`).sort(),
    ['js.wasox_js_arg', 'js.wasox_js_print_i64']);
}
if (name === 'mixed' || name === 'ornull') {
  assert.ok(report.host.every(i => i.module === 'js'), 'unexpected runtime dependency');
  assert.equal(report.initialPages, 0);
  assert.ok(!report.runtime.includes('wasox_register_copy'));
}
JS
  for m in sep lj; do
    [[ $builds == *$m* ]] || continue
    flag=; [ $m = lj ] && flag=-link-jsir
    mkdir -p "$d/$m" && (cd "$d" && cp "${srcs[@]}" "$m/")
    (cd "$d/$m" && PATH="$OX/bin:$PATH" ocamlopt -target wasm_of_ocaml $flag -O3 $opaque "${srcs[@]}" \
      "$here/stubs.wat" "$here/stubs.js" -o "$name.js") > "$d/$m.log" 2>&1 \
      || { cat "$d/$m.log"; exit 1; }
  done
  (cd "$d" && capture native ./native.exe)
  for m in $builds; do
    if [ "$m" = wasox ]; then cmd=("$here/../run.mjs" "${wasms[@]}"); else cmd=("$m/$name.js"); fi
    (cd "$d" && capture "$m" "$NODE" "${cmd[@]}")
    for stream in stdout stderr status order; do
      if [ "$stream" = order ] && ! { [ -s "$d/native.stdout" ] && [ -s "$d/native.stderr" ]; }; then continue; fi
      cmp "$d/native.$stream" "$d/$m.$stream"
    done
    echo "$name:$arg $m: ok"
    count=$((count + 1))
  done
done
if (( count < minimum )); then echo "missing comparisons: $count of $minimum" >&2; exit 1; fi
echo "$count comparisons passed"
