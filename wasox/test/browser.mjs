import assert from 'node:assert/strict';
import { execFile } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { createServer } from 'node:http';
import { tmpdir } from 'node:os';
import { promisify } from 'node:util';

const out = process.env.OUT || `${import.meta.dirname}/_build`;
const cases = [
  ['add', 0, ['42']],
  ['floatloop', 0, ['4607182418800017408']],
  ['floatloop', 2, ['4612811918334230528']],
  ['mixed', 0, ['error:Fatal error: exception Division_by_zero\n']],
  ['objcb', 0, ['0', '2', '0']],
  ['objcb', 1, ['7', '4', '102']],
  ['rtexn', 0, ['12', '2', '0', '7', '5']],
  ['rtexn', 3, ['113', '212', '319', '403', '513', 'error:Fatal error: exception Rtexn.E(3)\n']],
  ['strings', 6, ['48\nffffffcc\n48000000336\n-48\n']],
].filter(([name]) => process.argv.length === 2 || process.argv.slice(2).includes(name));
for (const arg of process.argv.slice(2)) assert.ok(cases.some(([name]) => name === arg), `unknown case ${arg}`);
const profile = mkdtempSync(`${tmpdir()}/wasox-chromium-`);
const server = createServer((request, response) => {
  const match = /^\/(\d+)\/(rt|reference)\/(.*)$/.exec(request.url);
  const test = match && cases[Number(match[1])];
  if (!test) return response.writeHead(404).end();
  const [name, arg] = test;
  const [, , mode, file] = match;
  if (!file) {
    return response.setHeader('Content-Type', 'text/html').end(`<!doctype html><body><script>
      ${arg ? `globalThis.process={env:{WASOX_ARG:${arg}}};` : ''}
      const events=[];
      console.log=x=>events.push(String(x));
      console.error=x=>events.push("error:"+x);
      addEventListener("error",e=>events.push("page:"+e.message));
      addEventListener("unhandledrejection",e=>events.push("rejection:"+e.reason));
      addEventListener("load",()=>setTimeout(()=>document.body.textContent=JSON.stringify(events),1500));
      </script>${name === 'add' ? `<script type=module>
      const {instance:{exports:e}}=await WebAssembly.instantiateStreaming(fetch("add.wasm"));
      e._initialize();
      const [n,exn]=e[Object.keys(e).find(s=>s.startsWith("camlAdd__add_"))](14n,28n,null);
      if(exn!==null)throw exn;
      console.log(n);
      </script>` : `<script src="${name}.js"></script>`}`);
  }
  const root = `${out}/${name}`;
  if (file === 'add.wasm' && name === 'add') {
    return response.setHeader('Content-Type', 'application/wasm')
      .end(readFileSync(`${root}/${mode === 'rt' ? 'add' : mode}.wasm`));
  }
  if (file !== `${name}.js` && file !== `${name}.assets/code.wasm`) return response.writeHead(404).end();
  response.setHeader('Content-Type', file.endsWith('.js') ? 'text/javascript' : 'application/wasm')
    .end(readFileSync(`${root}/${mode}/${file}`));
});
await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
try {
  for (const mode of process.env.WASOX_REFERENCE ? ['reference', 'rt'] : ['rt']) {
    for (const [i, [name, arg, expected]] of cases.entries()) {
      const { stdout } = await promisify(execFile)(process.env.CHROMIUM || 'chromium',
        ['--headless', '--disable-gpu', '--no-first-run', `--user-data-dir=${profile}`,
          '--virtual-time-budget=4000', '--dump-dom', `http://127.0.0.1:${server.address().port}/${i}/${mode}/`]);
      const observed = JSON.parse(stdout.match(/<body>(.*?)<\/body>/s)[1]);
      assert.deepEqual(observed, expected, `${mode} ${name}:${arg}: ${JSON.stringify(observed)}`);
      console.log(`Chromium ${mode} ${name}:${arg}: ok`);
    }
  }
} finally {
  server.close();
  rmSync(profile, { recursive: true, force: true });
}
