import { execFileSync } from 'node:child_process';
import { mkdirSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { basename, dirname, resolve } from 'node:path';
import { binding } from './host.mjs';

const [tmp, ...units] = process.argv.slice(2);
const here = import.meta.dirname;
const keep = [];
let out;
while (units[0] === '--export' || units[0] === '-o') {
  if (units.shift() === '--export') keep.push(units.shift());
  else out = units.shift();
}
out ??= units.at(-1)?.endsWith('.js') ? units.pop() : units.at(-1)?.replace(/\.wasm$/, '.js');
if (!units.length || !units.every(u => u.endsWith('.wasm')) || !/\.(wasm|js)$/.test(out)) {
  throw new Error('usage: link.sh [--export SYMBOL] [-o OUTPUT.wasm] UNIT.wasm ... [OUTPUT.js]');
}
if (units.some(u => resolve(u) === resolve(out))) throw new Error(`output would overwrite input: ${out}`);
const features = ['gc', 'reference-types', 'tail-call', 'multivalue', 'multimemory', 'simd', 'bulk-memory',
  'nontrapping-float-to-int', 'sign-ext', 'exception-handling'].map(f => `--enable-${f}`);
function wasm(tool, ...args) {
  return execFileSync(`wasm-${tool}`, [...features, ...args], { encoding: 'utf8', maxBuffer: 64 << 20 });
}
function importError(module, name) {
  const prefix = `(import "${module}" "${name}" `;
  const details = units.flatMap(unit => wasm('dis', unit).split('\n')
    .filter(line => line.trimStart().startsWith(prefix))
    .map(line => `${unit} requires ${line.trim()}`));
  throw new Error(`unresolved or incompatible import ${module}.${name}\n${details.join('\n')}`);
}
function merge(...args) {
  try {
    wasm('merge', ...args);
  } catch (error) {
    const mismatch = /mismatch when importing \w+ (\S+) from module (\S+)/.exec(error.stderr);
    if (mismatch) importError(mismatch[2], mismatch[1]);
    throw error;
  }
}
function dce(file, roots, output) {
  const graph = roots.map((name, i) => ({ name: `root${i}`, root: true, export: name }));
  writeFileSync(`${tmp}/graph.json`, JSON.stringify(graph));
  wasm('metadce', file, '-f', `${tmp}/graph.json`, '-o', output);
}
const load = file => new WebAssembly.Module(readFileSync(file));
const program = `${tmp}/units.wasm`;
const live = `${tmp}/live.wasm`;
const code = `${tmp}/code.wasm`;
if (units.length > 1) merge(...units.flatMap(u => [u, 'OCaml']), '-o', program);
const source = readFileSync(units.length === 1 ? units[0] : program);
const input = new WebAssembly.Module(source);
const exports = WebAssembly.Module.exports(input);
const symbols = exports.map(e => e.name);
const inits = symbols.filter(name => name.endsWith('.init'));
if (!inits.length) throw new Error('no unit initializers');
for (const name of keep) {
  if (!symbols.includes(name)) throw new Error(`unknown export: ${name}`);
}
function liveImports(registrations) {
  dce(program, [...inits, ...keep, ...registrations], live);
  wasm('opt', '-O3', '-O3', live, '-o', live);
  const required = new Set();
  for (const { module, name } of WebAssembly.Module.imports(load(live))) {
    if (module !== 'env') importError(module, name);
    required.add(name);
  }
  return required;
}
const metadata = units.length === 1 ? WebAssembly.Module.customSections(input, 'wasox.link') : [];
if (metadata.length > 1) throw new Error(`duplicate wasox.link section in ${units[0]}`);
const direct = metadata.length && keep.every(n =>
  exports.some(e => e.name === n && e.kind === 'function') && !/\.(init|register_arity|register_copy)$/.test(n));
const required = new Set();
if (direct) {
  try {
    const bytes = execFileSync(`${here}/../wasox.exe`, ['-link', String(metadata[0].byteLength), ...keep],
      { input: source, maxBuffer: 64 << 20, stdio: ['pipe', 'pipe', 'inherit'] });
    writeFileSync(code, bytes);
  } catch (error) {
    if (error.status !== 2) throw error;
    process.exit(2);
  }
} else {
  if (units.length === 1) merge(units[0], 'OCaml', '-o', program);
  for (const name of liveImports([])) required.add(name);
  const main = required.has('ocaml_exception') || required.has('caml_sys_exit') ||
    required.has('caml_unix_exit') || required.has('unix_exit');
  const imports = [];
  const calls = [];
  function init(module, name) {
    const id = `$i${calls.length}`;
    if (!/^[\w.$-]+$/.test(name)) throw new Error(`invalid initializer: ${name}`);
    imports.push(`(import "${module}" "${name}" (func ${id}))`);
    calls.push(`(call ${id})`);
  }
  const inputs = [`${here}/stubs.wat`, 'env'];
  const stubs = ['wasox_print_int', 'wasox_print_float', 'wasox_arg'];
  for (const name of stubs) required.delete(name);
  if (required.size) {
    const library = `${tmp}/runtime.wasm`;
    wasm('as', `${here}/_build/runtime.wat`, '-o', library);
    if (main) required.add('caml_main');
    const actions = execFileSync(`${here}/../wasox.exe`, ['-registrations', ...required],
      { encoding: 'utf8' }).trim().split('\n').filter(Boolean);
    const registrations = symbols.filter(name => actions.some(action => name.endsWith(`.${action}`)));
    if (registrations.length) {
      for (const name of liveImports(registrations)) if (!stubs.includes(name)) required.add(name);
      for (const name of registrations) init('OCaml', name);
    }
    const available = new Set(WebAssembly.Module.exports(load(library)).map(e => e.name));
    for (const name of required) if (!available.has(name)) importError('env', name);
    inputs.push(library, 'env');
  }
  for (const name of inits) init('OCaml', name);
  const body = calls.join(' ');
  writeFileSync(`${tmp}/start.wat`, `(module
  ${imports.join('\n  ')}
  ${main ? `(import "env" "caml_main" (func $main (param (ref func))))
  (func $start (result (ref eq)) ${body} (ref.i31 (i32.const 0)))
  (elem declare func $start)
  (func (export "_initialize") (call $main (ref.func $start)))`
    : `(func (export "_initialize") ${body})`})`);
  merge(...inputs, live, 'OCaml', `${tmp}/start.wat`, 'start', '-o', code);
  dce(code, ['_initialize', ...keep], code);
  wasm('opt', '--emit-exnref', '--closed-world', '-O3', '-O3', code, '-o', code);
}
const linked = load(code);
const host = WebAssembly.Module.imports(linked);
function report(launcher = '') {
  if (!process.env.WASOX_REPORT) return;
  writeFileSync(process.env.WASOX_REPORT, JSON.stringify({
    units, inits, keep, runtime: [...required], host,
    wasmBytes: readFileSync(code).length, jsBytes: Buffer.byteLength(launcher),
  }, null, 2) + '\n');
}
for (const i of host) {
  if (i.module !== 'js' || !Object.hasOwn(binding, i.name)) importError(i.module, i.name);
}
if (out.endsWith('.wasm')) {
  mkdirSync(dirname(out), { recursive: true });
  writeFileSync(out, readFileSync(code));
  report();
  process.exit(0);
}
const assets = out.slice(0, -3) + '.assets';
const src = basename(assets);
const js = host.map(i => `${i.name}:${binding[i.name]}`);
const launcher = `(()=>{
const file=${JSON.stringify(src + '/code.wasm')};
const node=globalThis.process?.versions?.node;
const imports={js:{${js.join(',')}}};
const load=node
  ?WebAssembly.instantiate(require("node:fs").readFileSync(__dirname+"/"+file),imports)
  :WebAssembly.instantiateStreaming(fetch(new URL(file,document.currentScript.src)),imports);
load.then(({instance})=>instance.exports._initialize());
})();\n`;
mkdirSync(assets, { recursive: true });
writeFileSync(`${assets}/code.wasm`, readFileSync(code));
writeFileSync(out, launcher);
report(launcher);
for (const file of ['start.wasm', 'runtime.wasm', 'roots.json']) {
  rmSync(`${assets}/${file}`, { force: true });
}
