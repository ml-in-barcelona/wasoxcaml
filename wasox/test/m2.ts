import { execFileSync, spawnSync } from 'node:child_process';
import { cpSync, existsSync, mkdirSync, readdirSync, readFileSync, statSync, writeFileSync } from 'node:fs';
import { loadavg } from 'node:os';

const env = (k: string): string => {
  const v = process.env[k];
  if (!v) throw new Error(`set ${k}`);
  return v;
};
const [outArg, ...only] = process.argv.slice(2);
if (!outArg) throw new Error('usage: OX=ox19 FULL=ox19-with-wasm_of_ocaml BINARYEN=dir-of-wasm-opt node wasox/test/m2.ts OUT [name ...]');
const repo = `${import.meta.dirname}/../..`, OX = env('OX'), FULL = env('FULL'), BINARYEN = env('BINARYEN');
const node = process.execPath;
const runs = Number(process.env.RUNS ?? 7);
const out = `${outArg}/m2`;
const samples = only.length ? only
  : readdirSync(`${repo}/wasm/test`).filter(f => f.endsWith('.ml')).map(f => f.slice(0, -3)).sort();
const builds = ['native', 'wasox', 'sep', 'lj'] as const;
type Build = typeof builds[number];

const compEnv = { ...process.env, PATH: `${FULL}/bin:${BINARYEN}:${process.env.PATH}` };
const clean = { ...process.env, PATH: (process.env.PATH ?? '').split(':').filter(p => !p.startsWith(BINARYEN)).join(':') };

function timed(cwd: string, cmd: string, args: string[], e = clean): number {
  const t = performance.now();
  const r = spawnSync(cmd, args, { cwd, env: e, encoding: 'utf8' });
  if (r.status !== 0) throw new Error(`${cwd}: ${cmd} ${args.join(' ')}\n${r.stdout}${r.stderr}`);
  return (performance.now() - t) / 1000;
}
const wasmBytes = (dir: string): number => existsSync(dir)
  ? readdirSync(dir).filter(f => f.endsWith('.wasm')).reduce((s, f) => s + statSync(`${dir}/${f}`).size, 0) : 0;
const command = (b: Build, name: string): [string, string[]] =>
  b === 'native' ? ['./native.exe', []] : [node, [`${b === 'wasox' ? 'rt' : b}/${name}.js`]];

function hyperfine(cwd: string, json: string, cmds: [string, string][], warmup = 1, n = runs): number[] {
  const args = ['-N', '--style', 'none', '--warmup', String(warmup), '--runs', String(n), '--export-json', json];
  for (const [label, c] of cmds) args.push('-n', label, c);
  execFileSync('hyperfine', args, { cwd, env: clean, stdio: ['ignore', 'ignore', 'inherit'] });
  return JSON.parse(readFileSync(json, 'utf8')).results.map((r: { median: number }) => r.median);
}

mkdirSync(out, { recursive: true });
const meta = { date: new Date().toISOString(), load: loadavg(), node: process.version, runs };
const [startup] = hyperfine(out, `${out}/startup.json`, [['node startup', `${node} -e 0`]], 3, 15);
type Row = { name: string, compile: Record<Build, number>, wasm: Record<string, number>, js: Record<string, number>,
  median: Record<Build, number> };
const rows: Row[] = [];
for (const name of samples) {
  const d = `${out}/${name}`;
  mkdirSync(d, { recursive: true });
  cpSync(`${repo}/wasm/test/${name}.ml`, `${d}/${name}.ml`);
  const compile = {} as Record<Build, number>;
  compile.native = timed(d, `${OX}/bin/ocamlopt`, ['-O3', `${name}.ml`, '-o', 'native.exe']);
  mkdirSync(`${d}/w`, { recursive: true });
  cpSync(`${d}/${name}.ml`, `${d}/w/${name}.ml`);
  compile.wasox = timed(`${d}/w`, `${repo}/wasox/wasoxc`, [`${name}.ml`, `../wasox/${name}.wasm`])
    + timed(d, `${repo}/wasox/runtime/link.sh`, [`wasox/${name}.wasm`, `rt/${name}.js`]);
  for (const m of ['sep', 'lj'] as const) {
    mkdirSync(`${d}/${m}`, { recursive: true });
    cpSync(`${d}/${name}.ml`, `${d}/${m}/${name}.ml`);
    compile[m] = timed(`${d}/${m}`, `${FULL}/bin/ocamlopt`,
      ['-target', 'wasm_of_ocaml', ...(m === 'lj' ? ['-link-jsir'] : []), '-O3', `${name}.ml`, '-o', `${name}.js`], compEnv);
  }
  for (const b of builds) {
    const [c, a] = command(b, name);
    execFileSync('sh', ['-c', `"$0" "$@" > ${b}.stdout 2> ${b}.stderr; echo $? > ${b}.status`, c, ...a],
      { cwd: d, env: clean });
    if (b === 'native') continue;
    for (const s of ['stdout', 'stderr', 'status']) {
      if (spawnSync('cmp', ['-s', `native.${s}`, `${b}.${s}`], { cwd: d }).status !== 0)
        throw new Error(`${name} ${b}: ${s} differs from native`);
    }
  }
  console.error(`${name}: 4 builds match native`);
  const cmds = builds.map(b => { const [c, a] = command(b, name); return [b, [c, ...a].join(' ')] as [string, string]; });
  const med = hyperfine(d, `${d}/hyperfine.json`, cmds);
  const median = Object.fromEntries(builds.map((b, i) => [b, med[i]])) as Record<Build, number>;
  const wasm = { wasox: wasmBytes(`${d}/rt/${name}.assets`), sep: wasmBytes(`${d}/sep/${name}.assets`),
    lj: wasmBytes(`${d}/lj/${name}.assets`) };
  const js = { wasox: statSync(`${d}/rt/${name}.js`).size, sep: statSync(`${d}/sep/${name}.js`).size,
    lj: statSync(`${d}/lj/${name}.js`).size };
  rows.push({ name, compile, wasm, js, median });
  console.error(`${name}: ${builds.map(b => `${b} ${(median[b] * 1000).toFixed(0)} ms`).join(', ')}`);
}
writeFileSync(`${out}/results.json`, JSON.stringify({ meta: { ...meta, loadEnd: loadavg(), startup }, rows }, null, 2));

const adj = (r: Row, b: Build) => b === 'native' ? r.median.native : r.median[b] - startup;
const geo = (xs: number[]) => Math.exp(xs.reduce((s, x) => s + Math.log(x), 0) / xs.length);
const ms = (x: number) => (x * 1000).toFixed(0);
const lines = [`Node startup median ${ms(startup)} ms, subtracted from Node timings. Runs ${runs}, load ${meta.load[0].toFixed(0)}→${loadavg()[0].toFixed(0)}.`,
  '', '| Sample | Native ms | Wasox ms | Sep ms | LJ ms | Best | Wasox/best | Wasox/sep | Wasox/lj | Wasox/native | Wasm KB wasox/sep/lj | Compile s native/wasox/sep/lj |',
  '|---|---|---|---|---|---|---|---|---|---|---|---|'];
const ok = { best: [] as number[], sep: [] as number[], lj: [] as number[], native: [] as number[] };
const flagged: string[] = [];
for (const r of rows) {
  const a = Object.fromEntries(builds.map(b => [b, adj(r, b)])) as Record<Build, number>;
  const bad = builds.filter(b => a[b] <= 0);
  const best = a.sep <= a.lj ? 'sep' : 'lj';
  const ratio = (x: number, y: number) => x > 0 && y > 0 ? x / y : NaN;
  const rb = ratio(a.wasox, a[best]), rs = ratio(a.wasox, a.sep), rl = ratio(a.wasox, a.lj), rn = ratio(a.wasox, a.native);
  if (bad.length) flagged.push(`${r.name}: nonpositive adjusted time for ${bad.join(', ')}`);
  for (const [k, v] of [['best', rb], ['sep', rs], ['lj', rl], ['native', rn]] as const) if (Number.isFinite(v)) ok[k].push(v);
  const f = (x: number) => Number.isFinite(x) ? x.toFixed(2) : 'n/a';
  lines.push(`| ${r.name} | ${ms(a.native)} | ${ms(a.wasox)} | ${ms(a.sep)} | ${ms(a.lj)} | ${best} | ${f(rb)} | ${f(rs)} | ${f(rl)} | ${f(rn)} | `
    + `${(r.wasm.wasox / 1024).toFixed(0)}/${(r.wasm.sep / 1024).toFixed(0)}/${(r.wasm.lj / 1024).toFixed(0)} | `
    + `${builds.map(b => r.compile[b].toFixed(1)).join('/')} |`);
}
lines.push('', `Geometric means (over ${ok.best.length}/${rows.length} programs with positive times):`,
  `- Wasox / best competitor per sample: ${geo(ok.best).toFixed(3)} (limit 1.10)`,
  `- Wasox / competitor separate: ${geo(ok.sep).toFixed(3)}`,
  `- Wasox / competitor -link-jsir: ${geo(ok.lj).toFixed(3)}`,
  `- Wasox / native: ${geo(ok.native).toFixed(3)} (limit 1.57)`,
  ...flagged.map(f => `- Flagged: ${f}`));
writeFileSync(`${out}/report.md`, lines.join('\n') + '\n');
console.log(lines.join('\n'));
