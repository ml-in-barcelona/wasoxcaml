#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
OX=${OX:?set OX to an OxCaml 5.4.0-ox19 install prefix}
NODE=${NODE:-node}
out=${OUT:-$here/_build}
mkdir -p "$out"
competitor=yes
stdlib=no
minimum=0
if [ "${1:-}" = --no-competitor ]; then competitor=no; shift; fi
if [ "${1:-}" = --stdlib ]; then
  shift
  stdlib=yes
  competitor=no
  out=$out/stdlib
  if [ "$#" = 0 ]; then
    root=$here/../../wasm/test
    samples=("$root"/*.ml "$root"/regress/*.ml)
    for dir in "$root"/regress/*/; do
      sources=("$dir"*.ml)
      if [ -f "${sources[0]}" ]; then samples+=("${dir%/}"); fi
    done
    samples=("${samples[@]##*/}")
    set -- "${samples[@]%.ml}"
    minimum=58
  fi
elif [ "${1:-}" = --full ]; then
  shift
  minimum=72
  if [ "$competitor" = yes ]; then minimum=128; fi
  if [ -n "${WASOX_REFERENCE:-}" ]; then minimum=$((minimum + 47)); fi
  set -- arrlen:8 clos:7 exc:7 f32array:7 farray:1048576 fib floatloop:1000 i32array:7 \
    i64array:1048576 i8array:7 lastarg:3 local:17 mixed:1000 mixedall:7 mixedimm:6 obj:5 \
    objarr:5 objcb:0 objcb:1 objfield:5 objmixed:5 ornull:7 recstatic:7 rtexn:0 rtexn:3 \
    rtexn:4 strings:6 tags:7 units/basic:5 units/xbench:1000 units/xclos:7 units/xswap:7 mixed:0 \
    bytes input:0 input:1 marshal output boundary domain digest units/copy:7 "$@"
fi
if [ "$#" = 0 ]; then set -- floatloop:1000 rtexn:3; fi
wasmtime=$(command -v wasmtime || true)
if [ -z "$wasmtime" ]; then echo "wasmtime is not on PATH: skipping the wasmtime column" >&2
elif [ "$minimum" != 0 ]; then
  if [ "$stdlib" = yes ]; then minimum=$((minimum + 56)); else minimum=$((minimum + 41)); fi
fi
skipped=0
if [ "$competitor" = yes ]; then
  out=$(cd "$out" && pwd)
  "$here/../wasox.exe" -assemble "$here/stubs.wat" > "$out/stubs.wasm"
fi
(
  mkdir -p "$out/add"
  cd "$out/add"
  echo 'let add a b = a + b' > add.ml
  "$here/../wasoxc" add.ml wasox/add.wasm
  cat "$here/prelude.ml" - > scoring.ml <<'ML'
let[@inline never] delta left right = left - right
let combine a b = delta (a * b) 987654321 + 5
let spare a = a + 1
ML
  "$here/../wasoxc" scoring.ml wasox/scoring.wasm
  if [ -n "${WASOX_REFERENCE:-}" ]; then
    mkdir -p reference
    cat "$here/prelude.ml" add.ml > reference/add.ml
    "$WASOX_REFERENCE/wasoxc" reference/add.ml old/add.wasm
  fi
  OX='' JSOO_WASM_SRC='' "$NODE" --input-type=module - "$here" <<'JS'
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { readFileSync, writeFileSync } from 'node:fs';
const here = process.argv[2];
const { memoryless } = await import(`${here}/module.mjs`);
const unit = new WebAssembly.Module(readFileSync('wasox/add.wasm'));
assert.equal(WebAssembly.Module.customSections(unit, 'wasox.link').length, 1);
const { name } = WebAssembly.Module.exports(unit).find(e => /^camlAdd__add_.*_code$/.test(e.name));
execFileSync(`${here}/../runtime/link.sh`, ['--export', name, '-o', 'add.wasm', 'wasox/add.wasm'],
  {env: {...process.env, WASOX_REPORT: 'link.json'}});
if (process.env.WASOX_REFERENCE) {
  execFileSync(`${process.env.WASOX_REFERENCE}/runtime/link.sh`,
    ['--export', name, '-o', 'reference.wasm', 'old/add.wasm']);
  const ref = await WebAssembly.instantiate(readFileSync('reference.wasm'));
  ref.instance.exports._initialize();
  assert.deepEqual(ref.instance.exports[name](14n, 28n, null), [42n, null]);
}
const bytes = readFileSync('add.wasm');
const module = memoryless(bytes);
const instance = await WebAssembly.instantiate(module);
assert.deepEqual(WebAssembly.Module.imports(module), []);
assert.deepEqual(Object.keys(instance.exports).sort(), ['_initialize', name]);
assert.ok(bytes.length < 256, `add grew to ${bytes.length} bytes`);
instance.exports._initialize();
assert.deepEqual(instance.exports[name](14n, 28n, null), [42n, null]);
console.log(`add: ok (${bytes.length} bytes, no imports or memory)`);
const raw = readFileSync('wasox/scoring.wasm');
const symbols = WebAssembly.Module.exports(new WebAssembly.Module(raw));
const find = f => symbols.find(e => e.kind === 'function' && e.name.startsWith(`camlScoring__${f}_`)).name;
const delta = find('delta'), combine = find('combine');
const link = (...names) => execFileSync(`${here}/../runtime/link.sh`,
  [...names.flatMap(n => ['--export', n]), '-o', 'scores.wasm', 'copy.wasm'], {stdio: 'pipe'});
writeFileSync('copy.wasm', raw);
link(combine);
const single = await WebAssembly.instantiate(memoryless(readFileSync('scores.wasm')));
assert.deepEqual(Object.keys(single.exports).sort(), ['_initialize', combine]);
single.exports._initialize();
assert.deepEqual(single.exports[combine](9n, 7n, null), [-987654253n, null]);
link(delta, combine);
const scores = readFileSync('scores.wasm');
const { exports: e } = await WebAssembly.instantiate(memoryless(scores));
assert.deepEqual(Object.keys(e).sort(), ['_initialize', combine, delta]);
e._initialize();
assert.deepEqual(e[delta](42n, 84n, null), [-42n, null]);
assert.deepEqual(e[combine](9n, 7n, null), [-987654253n, null]);
assert.deepEqual(e[delta](-(2n ** 62n), 1n, null), [2n ** 62n - 1n, null]);
assert.throws(() => link('missing'), /unknown export/);
raw[raw.length - 1] ^= 1;
writeFileSync('copy.wasm', raw);
assert.throws(() => link(combine), /rebuild the unit/);
assert.deepEqual(readFileSync('scores.wasm'), scores);
console.log('scoring: ok (selected exports, overflow, failed relink)');
JS
)
if [ "$stdlib" = yes ] && [ "$minimum" != 0 ]; then
  (
    mkdir -p "$out/unhandled"
    cd "$out/unhandled"
    cat > unhandled.ml <<'ML'
type _ Effect.t += Ask : int Effect.t
let () = print_int (try Effect.perform Ask with _ -> 42)
ML
    cat > saved.ml <<'ML'
open Effect
open Effect.Deep
type _ Effect.t += Ask : int t
let saved : (int, int) continuation option ref = ref None
let () =
  let value = match_with (fun () -> perform Ask + 2) ()
    { retc = Fun.id; exnc = raise;
      effc = fun (type a) (e : a Effect.t) -> match e with
        | Ask -> Some (fun (k : (a, _) continuation) -> saved := Some k; 40)
        | _ -> None }
  in
  let k = Option.get !saved in
  let resumed = continue k value in
  try ignore (continue k 0) with Continuation_already_resumed -> print_int resumed
ML
    for name in unhandled saved; do
      flags=(-O3)
      if [ "$name" = unhandled ]; then flags+=(-linkall); fi
      "$OX/bin/ocamlopt" "${flags[@]}" "$name.ml" -o native.exe > native.log 2>&1 || { cat native.log; exit 1; }
      ./native.exe > expected
      printf 42 | cmp - expected
      "$here/../wasoxc" "$name.ml" "wasox/$name.wasm" > compile.log 2>&1 || { cat compile.log; exit 1; }
      "$here/../runtime/link.sh" "wasox/$name.wasm" "rt/$name.js"
      "$NODE" "rt/$name.js" > answer
      cmp expected answer
      echo "$name: ok (effect handling)"
    done
    cat > optional.ml <<'ML'
type _ Effect.t += Prompt : int Effect.t
let ask () = Effect.perform Prompt
let sum a b = a + b
ML
    "$here/../wasoxc" optional.ml wasox/optional.wasm > compile.log 2>&1 || { cat compile.log; exit 1; }
    "$NODE" --input-type=module - "$here" <<'JS'
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { readFileSync } from 'node:fs';
const file = 'wasox/optional.wasm';
const unit = new WebAssembly.Module(readFileSync(file));
const link = prefix => {
  const { name } = WebAssembly.Module.exports(unit).find(e => e.kind === 'function' && e.name.startsWith(prefix));
  execFileSync(`${process.argv[2]}/../runtime/link.sh`, ['--export', name, '-o', 'only.wasm', file]);
  return [name, new WebAssembly.Module(readFileSync('only.wasm'))];
};
const [name, sum] = link('camlOptional__sum_');
assert.deepEqual(WebAssembly.Module.imports(sum), []);
const instance = new WebAssembly.Instance(sum);
instance.exports._initialize();
assert.deepEqual(instance.exports[name](14n, 28n, null), [42n, null]);
const [, ask] = link('camlOptional__ask_');
assert.ok(WebAssembly.Module.imports(ask).some(i => i.name === 'perform'));
console.log('optional: ok (only the effect export needs JSPI)');
JS
  )
fi
if [ "$stdlib" = no ] && [ "$minimum" != 0 ]; then
  (
    mkdir -p "$out/contract"
    cd "$out/contract"
    cat "$here/prelude.ml" - > helper.ml <<'ML'
external risky : unit -> unit = "missing_primitive"
let unused () = risky ()
let[@inline never] calc a b = a + b
ML
    echo 'let result a b = Helper.calc a b' > client.ml
    "$here/../wasoxc" helper.ml wasox/helper.wasm
    "$here/../wasoxc" client.ml wasox/client.wasm
    printf '%s\n' 'external risky : unit -> unit = "unknown_primitive"' 'let () = risky ()' > risk.ml
    "$here/../wasoxc" risk.ml wasox/risk.wasm
    "$NODE" --input-type=module - "$here/../env.wasm" <<'JS'
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
const { instance: { exports: { ocaml_exception: tag } } } = await WebAssembly.instantiate(readFileSync(process.argv[2]));
const env = {
  ocaml_exception: tag,
  javascript_exception: WebAssembly.JSTag,
  caml_wrap_exception(e) { throw e; },
  unknown_primitive() { throw new WebAssembly.Exception(tag, [7]); },
};
const { instance } = await WebAssembly.instantiate(readFileSync('wasox/risk.wasm'), {env});
assert.throws(instance.exports['camlRisk.init'], e => e.is(tag) && e.getArg(tag, 0) === 7);
console.log('risk: ok (unknown call preserves exception)');
JS
    for op in missing_primitive caml_int_of_string wasox_arg; do
      cat > caller.wat <<WAT
(module
  (import "env" "$op" (func \$op (param i32) (result i32)))
  (func (export "Caller.init"))
  (func (export "use") (result i32) (call \$op (i32.const 7))))
WAT
      "$here/../wasox.exe" -assemble caller.wat > caller.wasm
      "$here/../runtime/link.sh" -o dead.wasm caller.wasm
      if "$here/../runtime/link.sh" --export use -o dead.wasm caller.wasm 2> error; then
        echo "accepted invalid import $op" >&2; exit 1
      fi
      grep -F 'caller.wasm' error | grep -F "$op" | grep -F '(param i32) (result i32)'
      "$NODE" -e 'new WebAssembly.Instance(new WebAssembly.Module(require("fs").readFileSync("dead.wasm"))).exports._initialize()'
    done
    cat > state.wat <<'WAT'
(module
  (global $v (export "v") (mut i32) (i32.const 1))
  (func (export "State.init") (global.set $v (i32.mul (global.get $v) (i32.const 10))))
  (func (export "read") (result i32) (global.get $v)))
WAT
    cat > update.wat <<'WAT'
(module
  (import "OCaml" "v" (global $v (mut i32)))
  (import "OCaml" "v" (global $wrong i32))
  (func (export "Update.init") (global.set $v (i32.add (global.get $v) (i32.const 2))))
  (func (export "wrong") (result i32) (global.get $wrong)))
WAT
    for u in state update; do "$here/../wasox.exe" -assemble "$u.wat" > "$u.wasm"; done
    "$NODE" --input-type=module - "$here" <<'JS'
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
const here = process.argv[2];
const { memoryless } = await import(`${here}/module.mjs`);
const linker = `${here}/../runtime/link.sh`;
const link = (name, ...units) => {
  execFileSync(linker, ['--export', name, '-o', 'linked.wasm', ...units],
    {stdio: 'pipe'});
  return readFileSync('linked.wasm');
};
const pair = ['wasox/helper.wasm', 'wasox/client.wasm'];
const symbol = (file, prefix) => WebAssembly.Module.exports(new WebAssembly.Module(readFileSync(file)))
  .find(e => e.kind === 'function' && e.name.startsWith(prefix)).name;
const result = symbol(pair[1], 'camlClient__result_');
const sum = link(result, ...pair);
const module = memoryless(sum);
assert.deepEqual(WebAssembly.Module.imports(module), []);
const {exports: e} = new WebAssembly.Instance(module);
assert.deepEqual(Object.keys(e).sort(), ['_initialize', result]);
e._initialize();
assert.deepEqual(e[result](14n, 28n, null), [42n, null]);
assert.throws(() => link(symbol(pair[0], 'camlHelper__unused_'), ...pair), /missing_primitive/);
assert.throws(() => link('camlHelper', ...pair), /missing_primitive/);
assert.deepEqual(readFileSync('linked.wasm'), sum);
console.log(`units: ok (${sum.length} bytes, no imports or memory, dead primitive)`);
function run(bytes) {
  const { exports: e } = new WebAssembly.Instance(memoryless(bytes));
  assert.deepEqual(Object.keys(e).sort(), ['_initialize', 'read']);
  e._initialize();
  return e.read();
}
const inputs = ['state.wasm', 'update.wasm'];
const bytes = link('read', ...inputs);
assert.equal(run(bytes), 12);
assert.equal(run(link('read', 'update.wasm', 'state.wasm')), 30);
assert.deepEqual(link('read', ...inputs), bytes);
assert.throws(() => link('wrong', ...inputs), /update.wasm requires OCaml.v .*state.wasm provides/);
assert.throws(() => link('read', ...inputs, 'state.wasm'), /duplicate definition/);
const stale = readFileSync('wasox/risk.wasm');
stale[stale.length - 1] ^= 1;
writeFileSync('stale.wasm', stale);
assert.throws(() => link('read', ...inputs, 'stale.wasm'), /stale.wasm: .*rebuild the unit/);
assert.deepEqual(readFileSync('linked.wasm'), bytes);
mkdirSync('blocked.js', {recursive: true});
mkdirSync('blocked.assets', {recursive: true});
writeFileSync('blocked.assets/code.wasm', bytes);
assert.throws(() => execFileSync(linker, ['state.wasm', 'blocked.js'], {stdio: 'pipe'}), /blocked.js/);
assert.deepEqual(readFileSync('blocked.assets/code.wasm'), bytes);
if (process.env.WASM_OPT === '1') {
  assert.throws(() => execFileSync(process.execPath,
    [`${here}/../runtime/link.mjs`, '.', '-o', 'linked.wasm', ...inputs],
    {env: {...process.env, PATH: ''}, stdio: 'pipe'}), /WASM_OPT=1 requires wasm-opt/);
  assert.deepEqual(readFileSync('linked.wasm'), bytes);
}
console.log('units: ok (shared state, order, selected export, failed relink)');
JS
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
  expected=0
  case "$name:$arg" in mixed:0|objcb:[1-9]*|objcb:-*|obj:*|rtexn:3|boundary:*) expected=2;; esac
  d=$out/$name$opaque; mkdir -p "$d"
  src=$here units=$name
  native_stubs=("$here/stubs.c")
  if [ "$stdlib" = yes ]; then
    builds=rt
    native_stubs=()
    src=$here/../../wasm/test
    [ -f "$src/$name.ml" ] || src=$src/regress
    if [ -d "$src/$name" ]; then
      src=$src/$name
      order=$(cd "$src" && "$OX/bin/ocamlopt" -depend -sort ./*.ml)
      units=${order//.ml/}
    fi
    case "$name" in comp_uncaught) expected=2;; rt_output) expected=7;; esac
  elif [ -d "$here/$name" ]; then
    src=$here/$name units=$(cat "$src/order") name=${name##*/}$opaque
  fi
  if [ -n "${WASOX_REFERENCE:-}" ]; then builds+=" reference"; fi
  srcs=() wasms=()
  for u in $units; do
    if [ "$stdlib" = yes ]; then cp "$src/$u.ml" "$d/$u.ml"
    else cat "$here/prelude.ml" "$src/$u.ml" > "$d/$u.ml"; fi
    srcs+=("$u.ml"); wasms+=("wasox/$u.wasm")
  done
  if [ "$name" = input ]; then printf 'ZZZ\n' > "$d/sample.txt"; fi
  (cd "$d" && "$OX/bin/ocamlopt" -O3 $opaque "${srcs[@]}" "${native_stubs[@]}" -o native.exe) > "$d/native.log" 2>&1 \
    || { cat "$d/native.log"; exit 1; }
  (cd "$d" && for u in $units; do "$here/../wasoxc" $opaque "$u.ml" "wasox/$u.wasm" || exit; done) > "$d/wasm.log" 2>&1 \
    || { cat "$d/wasm.log"; exit 1; }
  (cd "$d" && WASOX_REPORT=link.json "$here/../runtime/link.sh" "${wasms[@]}" "rt/$name.js") > "$d/rt.log" 2>&1 \
    || { cat "$d/rt.log"; exit 1; }
  if [ -n "$wasmtime" ]; then
    if (cd "$d" && "$here/../runtime/link.sh" --host wasmtime -o "wasmtime/$name.wasm" "${wasms[@]}") \
        > "$d/wasmtime.log" 2>&1; then
      builds+=" wasmtime"
    elif missing=$(grep -o 'requires js\.[A-Za-z0-9_]* .*: unresolved import' "$d/wasmtime.log"); then
      missing=${missing#requires }
      echo "$name:$arg wasmtime: skipped, the adapter lacks ${missing%% *}"
      skipped=$((skipped + 1))
    else
      cat "$d/wasmtime.log"; exit 1
    fi
  fi
  if [ -n "${WASOX_REFERENCE:-}" ]; then
    (cd "$d" && for u in $units; do "$WASOX_REFERENCE/wasoxc" $opaque "$u.ml" "old/$u.wasm" || exit; done &&
      "$WASOX_REFERENCE/runtime/link.sh" "${wasms[@]/#wasox/old}" "reference/$name.js") > "$d/ref.log" 2>&1 \
      || { cat "$d/ref.log"; exit 1; }
  fi
  "$NODE" --input-type=module - "$d/rt" "$name" "$here" <<'JS'
import assert from 'node:assert/strict';
import { readFileSync, readdirSync, writeFileSync } from 'node:fs';
const [, , rt, name, here] = process.argv;
const { memoryless } = await import(`${here}/module.mjs`);
const dir = `${rt}/${name}.assets`;
assert.deepEqual(readdirSync(dir), ['code.wasm']);
const code = readFileSync(`${dir}/code.wasm`);
const bytes = code.length + readFileSync(`${rt}/${name}.js`).length;
const reportPath = `${rt}/../link.json`;
const report = JSON.parse(readFileSync(reportPath));
assert.equal(report.jsBytes + report.wasmBytes, bytes);
const module = memoryless(code);
assert.ok(WebAssembly.Module.imports(module).every(i => i.module === 'js'), 'unresolved import');
report.initialPages = 0;
report.canGrow = false;
writeFileSync(reportPath, JSON.stringify(report, null, 2) + '\n');
const limit = { floatloop: 1024, rtexn: 16384 }[name];
if (limit) assert.ok(bytes < limit, `${name} bundle grew to ${bytes} bytes`);
if (limit || name === 'mixed') console.log(`${name}: ${code.length} Wasm, ${bytes} bytes total`);
if (name === 'floatloop') {
  const unit = new WebAssembly.Module(readFileSync(`${rt}/../wasox/${name}.wasm`));
  assert.equal(WebAssembly.Module.customSections(unit, 'wasox.link').length, 1);
  assert.deepEqual(WebAssembly.Module.imports(module).map(i => `${i.module}.${i.name}`).sort(),
    ['js.wasox_js_arg', 'js.wasox_js_print_i64']);
}
if (name === 'mixed' || name === 'ornull') {
  assert.ok(report.host.every(i => i.module === 'js'), 'unexpected runtime dependency');
  assert.ok(!report.runtime.includes('wasox_register_copy'));
}
JS
  for m in sep lj; do
    [[ $builds == *$m* ]] || continue
    flag=; [ $m = lj ] && flag=-link-jsir
    mkdir -p "$d/$m" && (cd "$d" && cp "${srcs[@]}" "$m/")
    (cd "$d/$m" && PATH="$OX/bin:$PATH" ocamlopt -target wasm_of_ocaml $flag -O3 $opaque "${srcs[@]}" \
      "$out/stubs.wasm" "$here/stubs.js" -o "$name.js") > "$d/$m.log" 2>&1 \
      || { cat "$d/$m.log"; exit 1; }
  done
  (
    cd "$d"
    if [ "$name" = rt_deep ]; then ulimit -s 65000 2>/dev/null || ulimit -s "$(ulimit -H -s)"; fi
    capture native ./native.exe
  )
  for m in $builds; do
    case "$m" in
      wasox) cmd=("$NODE" "$here/../run.mjs" "${wasms[@]}") ;;
      wasmtime) cmd=("$wasmtime" run -W max-wasm-stack=1073741824 --dir . --env PATH --env "WASOX_ARG=$arg"
                     "wasmtime/$name.wasm") ;;
      *) cmd=("$NODE" "$m/$name.js") ;;
    esac
    (cd "$d" && capture "$m" "${cmd[@]}")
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
if [ "$skipped" != 0 ]; then echo "$skipped wasmtime links skipped"; fi
