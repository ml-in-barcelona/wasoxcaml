export const binding = {
  wasox_js_print_i64: n => node ? require("node:fs").writeSync(1, n + "\n") : console.log(String(n)),
  wasox_js_arg: () => BigInt(globalThis.process?.env.WASOX_ARG || 0),
  javascript_exception: 'WebAssembly.JSTag',
  make: n => new Uint8Array(n),
  put: (a, i, v) => { a[i] = v; },
  get: (a, i) => a[i],
  length: a => a.length,
  errorBytes: e => new TextEncoder().encode(String(e)),
  fatal: (name, kind, number, text) => {
    const decode = bytes => new TextDecoder().decode(bytes);
    const arg = kind === 1 ? number : kind === 2 ? JSON.stringify(decode(text)) : '_';
    const message = 'Fatal error: exception ' + decode(name) + (kind ? `(${arg})` : '') + '\n';
    if (node) require('node:fs').writeSync(2, message);
    else console.error(message);
  },
  exit: status => { if (node) process.exitCode = status; },
  parse: bytes => {
    const invalid = 1n << 62n;
    const match = /^([+-]?)(0[xobu])?([0-9a-f][0-9a-f_]*)$/i.exec(new TextDecoder().decode(bytes));
    if (!match) return invalid;
    const [, sign, prefix, digits] = match;
    const base = { '0x': 16, '0o': 8, '0b': 2, '0u': 10 }[prefix?.toLowerCase()] ?? 10;
    let n = 0n;
    for (const c of digits) {
      if (c === '_') continue;
      const d = parseInt(c, 16);
      if (d >= base) return invalid;
      n = n * BigInt(base) + BigInt(d);
      if (n >= 2n * invalid) return invalid;
    }
    if (sign === '-') n = -n;
    if (!prefix && (n < -invalid || n >= invalid)) return invalid;
    return BigInt.asIntN(63, n);
  },
  format: (bytes, n, width) => {
    const match = /^%([-+ #0]*)(\d*)(?:\.(\d*))?[lnL]?([diuoxX])$/.exec(new TextDecoder().decode(bytes));
    if (!match) return null;
    const [, flags, size, precision, kind] = match;
    const signed = kind === 'd' || kind === 'i';
    if (!signed) n = BigInt.asUintN(width, n);
    const radix = kind === 'o' ? 8 : kind.toLowerCase() === 'x' ? 16 : 10;
    let digits = (n < 0n ? -n : n).toString(radix).padStart(Number(precision), '0');
    if (kind === 'X') digits = digits.toUpperCase();
    let prefix = n < 0n ? '-' : signed && flags.includes('+') ? '+' : signed && flags.includes(' ') ? ' ' : '';
    if (flags.includes('#') && n && radix !== 10) prefix = radix === 8 ? '0' : '0' + kind;
    const left = flags.includes('-');
    if (!left && flags.includes('0') && precision === undefined) digits = digits.padStart(size - prefix.length, '0');
    const text = prefix + digits;
    return new TextEncoder().encode(left ? text.padEnd(size) : text.padStart(size));
  },
  buffer: () => [],
  append: (buffer, bytes) => { buffer.push(bytes); },
  open: path => {
    if (!node) throw new Error('File input is unavailable in this browser');
    return require('node:fs').openSync(path, 'r');
  },
  read: (fd, len) => {
    const buf = new Uint8Array(len);
    return buf.subarray(0, require('node:fs').readSync(fd, buf, 0, len, null));
  },
  close: fd => require('node:fs').closeSync(fd),
  flush: (fd, buffer) => {
    if (!buffer.length) return;
    if (node) {
      const fs = require('node:fs');
      for (const bytes of buffer) {
        let pos = 0;
        while (pos < bytes.length) pos += fs.writeSync(fd, bytes, pos, bytes.length - pos);
      }
    } else {
      const decoder = new TextDecoder();
      const text = buffer.map(b => decoder.decode(b, { stream: true })).join('') + decoder.decode();
      if (fd === 2) console.error(text);
      else console.log(text);
    }
    buffer.length = 0;
  },
};
