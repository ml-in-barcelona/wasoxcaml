import assert from 'node:assert/strict';
import { execFileSync, spawnSync } from 'node:child_process';
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { basename, resolve } from 'node:path';

const here = import.meta.dirname;
const out = resolve(process.env.OUT || `${here}/_build`);
const reference = process.env.WASOX_REFERENCE;
assert.ok(reference, 'set WASOX_REFERENCE to the built wasox/ directory at 045a196029');
const modes = { reference, rt: resolve(here, '..') };
const text = path => readFileSync(path, 'utf8');
const median = values => {
  const sorted = values.toSorted((a, b) => a - b);
  return (sorted[Math.floor((sorted.length - 1) / 2)] + sorted[Math.floor(sorted.length / 2)]) / 2;
};

function build(dir, mode, units) {
  const root = modes[mode];
  const cwd = `${dir}/bench/${mode}`;
  mkdirSync(cwd, { recursive: true });
  const files = units.map(unit => {
    const src = text(`${dir}/${unit}.ml`);
    const file = `${unit}.ml`;
    writeFileSync(`${cwd}/${file}`, unit === units.at(-1)
      ? src.replace(/^let \(\) =$/m, 'let run () =') : src);
    const wasm = `wasox/${unit}.wasm`;
    execFileSync(`${root}/wasoxc`, [file, wasm], { cwd });
    return wasm;
  });
  const mod = new WebAssembly.Module(readFileSync(`${cwd}/${files.at(-1)}`));
  const run = WebAssembly.Module.exports(mod).find(e => /__run_.*_code$/.test(e.name));
  assert.ok(run, `missing callable loop: ${cwd}`);
  execFileSync(`${root}/runtime/link.sh`, ['--export', run.name, ...files, 'bench.js'], { cwd });
  return cwd;
}

function measure(cwd, arg, hot) {
  const start = performance.now();
  const child = spawnSync(process.execPath, ['-e', `
    let instance;
    const instantiate = WebAssembly.instantiate;
    WebAssembly.instantiate = async (...args) => {
      const result = await instantiate(...args);
      instance = result.instance;
      return result;
    };
    require('./bench.js');
    process.once('beforeExit', () => {
      const e = instance.exports;
      const run = e[Object.keys(e).find(k => k.includes('__run_'))];
      const times = [];
      for (let i = 0; i < ${hot ? 5 : 0}; i++) {
        const start = performance.now();
        const [, exn] = run(0n, null);
        if (exn !== null) throw exn;
        if (i >= 2) times.push(performance.now() - start);
      }
      const pages = Object.values(e).filter(v => v instanceof WebAssembly.Memory)
        .reduce((sum, v) => sum + v.buffer.byteLength / 65536, 0);
      console.error(JSON.stringify({times, pages, peakKiB: process.resourceUsage().maxRSS}));
    });
  `], { cwd, env: { ...process.env, WASOX_ARG: arg }, encoding: 'utf8' });
  const elapsed = performance.now() - start;
  assert.equal(child.status, 0, child.stderr);
  const stats = JSON.parse(child.stderr);
  return { ...stats, ms: hot ? median(stats.times) : elapsed, output: child.stdout };
}

for (const [test, arg] of [['mixed', 1000], ['farray', 1048576], ['i64array', 1048576], ['units/xbench', 1000]]) {
  const dir = `${out}/${test}`;
  const units = test.includes('/') ? text(`${here}/${test}/order`).trim().split(/\s+/) : [basename(test)];
  const native = execFileSync(`${dir}/native.exe`, { env: { ...process.env, WASOX_ARG: arg }, encoding: 'utf8' });
  const dirs = Object.fromEntries(Object.keys(modes).map(mode => [mode, build(dir, mode, units)]));
  for (const hot of [false, true]) {
    const pairs = [];
    for (let i = 0; i < (hot ? 4 : 12); i++) {
      const pair = {};
      for (const mode of i % 2 ? ['rt', 'reference'] : ['reference', 'rt']) {
        const sample = measure(dirs[mode], arg, hot);
        assert.equal(sample.output, hot ? native.repeat(5) : '');
        pair[mode] = sample;
      }
      pairs.push(pair);
    }
    const phase = hot ? 'hot' : 'cold';
    writeFileSync(`${dir}/bench/${phase}.json`, JSON.stringify(pairs, null, 2));
    const ratios = pairs.map(p => p.rt.ms / p.reference.ms);
    const ratio = median(ratios);
    console.log(`${test} ${phase} candidate/reference ${ratio.toFixed(3)}x`);
    for (const mode of Object.keys(modes)) {
      const samples = pairs.map(p => p[mode]);
      console.log(`  ${mode}: ${median(samples.map(s => s.ms)).toFixed(1)} ms, ` +
        `${Math.max(...samples.map(s => s.peakKiB))} KiB peak RSS, ${samples[0].pages} exported memory pages`);
    }
    if (ratio > 1.05 && ratios.filter(r => r > 1.05).length >= pairs.length * 0.75) {
      console.error(`${test} ${phase}: investigate repeatable slowdown over 5%`);
      process.exitCode = 1;
    }
  }
}
