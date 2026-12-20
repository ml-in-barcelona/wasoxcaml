import assert from 'node:assert/strict';

export function memoryless(bytes) {
  const module = new WebAssembly.Module(bytes);
  assert.ok(WebAssembly.Module.imports(module).every(i => i.kind !== 'memory'));
  let pos = 8;
  while (pos < bytes.length) {
    const id = bytes[pos++];
    let size = 0, shift = 0;
    for (;;) {
      const byte = bytes[pos++];
      size += (byte & 127) * 2 ** shift;
      if (byte < 128) break;
      shift += 7;
    }
    assert.notEqual(id, 5, 'unexpected linear memory section');
    pos += size;
  }
  assert.deepEqual(WebAssembly.Module.customSections(module, 'wasox.link'), []);
  return module;
}
