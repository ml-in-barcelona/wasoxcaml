import { execFileSync } from 'node:child_process';
import { linkSync, mkdirSync, mkdtempSync, readFileSync, renameSync, rmSync, statSync, writeFileSync } from 'node:fs';
import { basename, dirname, resolve } from 'node:path';
import { binding } from './host.mjs';

const [tmp, ...units] = process.argv.slice(2);
const here = import.meta.dirname;
const keep = [];
let out;
let engine = 'node';
while (['--export', '-o', '--host'].includes(units[0])) {
  const option = units.shift();
  if (option === '--export') keep.push(units.shift());
  else if (option === '--host') engine = units.shift();
  else out = units.shift();
}
const wasi = engine === 'wasmtime';
if (!wasi) out ??= units.at(-1)?.endsWith('.js') ? units.pop() : units.at(-1)?.replace(/\.wasm$/, '.js');
if (!units.length || !units.every(u => u.endsWith('.wasm')) || !/\.(wasm|js)$/.test(out)
    || !['node', 'wasmtime'].includes(engine) || (wasi && !out.endsWith('.wasm'))) {
  throw new Error('usage: link.sh [--host node|wasmtime] [--export SYMBOL] [-o OUTPUT.wasm] UNIT.wasm ... [OUTPUT.js]');
}
const assets = out.slice(0, -3) + '.assets';
const target = out.endsWith('.wasm') ? out : `${assets}/code.wasm`;
if (units.some(u => resolve(u) === resolve(target))) throw new Error(`output would overwrite input: ${target}`);
const args = ['-link', ...(wasi ? ['--wasi'] : []), `${here}/_build`, `${tmp}/runtime`];
const inits = [];
const sources = units.map(file => {
  const bytes = readFileSync(file);
  const unit = new WebAssembly.Module(bytes);
  const sections = WebAssembly.Module.customSections(unit, 'wasox.link');
  if (sections.length > 1 || sections[0]?.byteLength === 0) {
    throw new Error(`invalid wasox.link section in ${file}; rebuild the unit`);
  }
  args.push(file, String(sections[0]?.byteLength ?? 0), String(bytes.length));
  for (const { name } of WebAssembly.Module.exports(unit)) {
    if (name.endsWith('.init')) inits.push(name);
  }
  return bytes;
});
const opts = { maxBuffer: 64 << 20, stdio: ['pipe', 'pipe', 'inherit'] };
let code;
try {
  code = execFileSync(`${here}/../wasox.exe`, [...args, '--', ...new Set(keep)], {
    ...opts, input: Buffer.concat(sources),
  });
} catch (error) {
  if (error.status !== 2) throw error;
  process.exit(2);
}
const features = ['gc', 'reference-types', 'tail-call', 'multivalue', 'simd', 'bulk-memory',
  'nontrapping-float-to-int', 'sign-ext', 'exception-handling'];
const libc = wasi ? WebAssembly.Module.imports(new WebAssembly.Module(code)).filter(i => i.module === 'libc') : [];
if (libc.length) {
  writeFileSync(`${tmp}/program.wasm`, code);
  try {
    execFileSync('wasm-merge', [
      ...features.map(f => `--enable-${f}`), `${here}/c/libc.wasm`, 'libc', `${tmp}/program.wasm`, 'program',
      '--skip-export-conflicts', '-o', `${tmp}/merged.wasm`,
    ], opts);
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
    const names = libc.filter(i => i.kind === 'function').map(i => i.name).join(', ');
    console.error(`This program needs ${names} from libc.wasm, which requires wasm-merge (Binaryen) on PATH.`);
    process.exit(2);
  }
  code = readFileSync(`${tmp}/merged.wasm`);
}
if (process.env.WASM_OPT === '1') {
  try {
    code = execFileSync('wasm-opt', [
      ...features.map(f => `--enable-${f}`), '--closed-world', '-O3', '-O3', '-', '-o', '-',
    ], { ...opts, input: code });
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
    console.error('WASM_OPT=1 requires wasm-opt on PATH. Unset WASM_OPT to link without Binaryen.');
    process.exit(2);
  }
}
const host = WebAssembly.Module.imports(new WebAssembly.Module(code));
function report(launcher = '') {
  if (!process.env.WASOX_REPORT) return;
  const runtime = readFileSync(`${tmp}/runtime`, 'utf8').split('\n').filter(Boolean);
  writeFileSync(process.env.WASOX_REPORT, JSON.stringify({
    units, inits, keep, runtime, host, wasmBytes: code.length, jsBytes: Buffer.byteLength(launcher),
  }, null, 2) + '\n');
}
for (const i of host) {
  if (wasi ? i.module !== 'wasi_snapshot_preview1' : i.module !== 'js' || !Object.hasOwn(binding, i.name)) {
    throw new Error(`unresolved host import ${i.module}.${i.name}`);
  }
}
function launcher() {
  const src = basename(assets);
  const helpers = new Set();
  const js = host.map(({name}) => {
    const entry = binding[name];
    if (!Array.isArray(entry)) return `${name}:${entry}`;
    const [helper, value] = entry;
    helpers.add(helper);
    return `${name}:${value}`;
  });
  const setup = [...helpers].map(make => `const ${make.name}=(${make})();\n`).join('');
  const initialize = [...helpers].some(make => make.name === 'fibers')
    ? 'WebAssembly.promising(instance.exports._initialize)' : 'instance.exports._initialize';
  return `(()=>{
const file=${JSON.stringify(src + '/code.wasm')};
const node=globalThis.process?.versions?.node;
${setup}const imports={js:{${js.join(',')}}};
const load=node
  ?WebAssembly.instantiate(require("node:fs").readFileSync(__dirname+"/"+file),imports)
  :WebAssembly.instantiateStreaming(fetch(new URL(file,document.currentScript.src)),imports);
load.then(({instance})=>${initialize}());
})();\n`;
}
const script = out.endsWith('.js') ? launcher() : '';
mkdirSync(dirname(target), { recursive: true });
const stage = mkdtempSync(`${dirname(out)}/.wasox-`);
try {
  writeFileSync(`${stage}/code`, code);
  if (script) writeFileSync(`${stage}/launcher`, script);
  const previous = script && statSync(target, {throwIfNoEntry: false});
  if (previous) linkSync(target, `${stage}/previous`);
  report(script);
  renameSync(`${stage}/code`, target);
  if (script) {
    try {
      renameSync(`${stage}/launcher`, out);
    } catch (error) {
      if (previous) renameSync(`${stage}/previous`, target);
      else rmSync(target);
      throw error;
    }
    for (const file of ['start.wasm', 'runtime.wasm', 'roots.json']) {
      rmSync(`${assets}/${file}`, { force: true });
    }
  }
} finally {
  rmSync(stage, { recursive: true, force: true });
}
