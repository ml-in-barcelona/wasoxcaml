import { exactArithmetic, errorFunctions, power, digest } from './numeric.mjs';

function ephemerons() {
  const tables = new WeakMap();
  const key = slot => slot instanceof WeakRef ? slot.deref() ?? null : slot ?? null;
  function read(table) {
    let value = table.data;
    for (const i of table.indices) {
      const object = key(table.keys[i]);
      if (object === null) return null;
      value = value.get(object);
    }
    return value;
  }
  function write(table, value) {
    table.indices = [];
    if (value !== null) {
      for (let i = table.keys.length - 1; i >= 0; i--) {
        const object = key(table.keys[i]);
        if (object !== null && typeof object === 'object') {
          value = new WeakMap([[object, value]]);
          table.indices.unshift(i);
        }
      }
    }
    table.data = value;
  }
  return {
    create: t => tables.set(t, { keys: [], data: null, indices: [] }),
    get: (t, i) => key(tables.get(t).keys[i]),
    set: (t, i, v) => {
      const table = tables.get(t);
      const value = read(table);
      table.keys[i] = v !== null && typeof v === 'object' ? new WeakRef(v) : v;
      write(table, value);
    },
    data: t => read(tables.get(t)),
    store: (t, v) => write(tables.get(t), v),
    blit: (s, i, d, j, n) => {
      const dest = tables.get(d);
      const value = read(dest);
      const keys = tables.get(s).keys.slice(i, i + n);
      for (let k = 0; k < n; k++) dest.keys[j + k] = keys[k];
      write(dest, value);
    },
  };
}

function fibers() {
  const paused = new WeakMap();
  const entries = new WeakMap();
  const discarded = {};
  let current = { parent: null };
  const wait = () => new Promise((resolve, reject) => {
    current.wake = resolve;
    current.fail = reject;
  });
  const switchTo = (target, event) => {
    const result = wait();
    current = target;
    target.wake(event);
    return result;
  };
  function start(retc, exnc, effc, body, closure, arg) {
    if (!entries.has(body)) entries.set(body, WebAssembly.promising(body));
    const result = wait();
    const child = { parent: current, effc };
    current = child;
    queueMicrotask(() => {
      entries.get(body)(arg, closure).then(([value, error]) => {
        current = child.parent;
        current.wake(error === null
          ? [value, null, retc, null]
          : [error, null, exnc, null]);
      }, error => {
        if (error === discarded) {
          child.parent?.fail(discarded);
          return;
        }
        current = child.parent;
        current.fail(error);
      });
    });
    return result;
  }
  function resume(k, value, error, alreadyResumed) {
    const stack = paused.get(k);
    if (!stack) return [null, alreadyResumed, null, null];
    paused.delete(k);
    stack.last.parent = current;
    return switchTo(stack.first, [value, error, null, null]);
  }
  function discard(k) {
    const stack = paused.get(k);
    if (stack) {
      paused.delete(k);
      stack.first.fail(discarded);
    }
  }
  function perform(eff, k, unhandled) {
    const stack = paused.get(k);
    if (!current.parent) {
      const error = unhandled(eff);
      return stack ? resume(k, null, error) : [null, error, null, null];
    }
    if (stack) {
      stack.last.parent = current;
      stack.last = current;
    } else {
      paused.set(k, { first: current, last: current });
    }
    const target = current.parent;
    current.parent = null;
    return switchTo(target, [eff, null, current.effc, k]);
  }
  return { start, perform, resume, discard };
}

export const binding = {
  start_fiber: [fibers, 'new WebAssembly.Suspending(fibers.start)'],
  perform: [fibers, 'new WebAssembly.Suspending(fibers.perform)'],
  resume: [fibers, 'new WebAssembly.Suspending(fibers.resume)'],
  discard: [fibers, 'fibers.discard'],
  weak_create: [ephemerons, 'ephemerons.create'],
  weak_get: [ephemerons, 'ephemerons.get'],
  weak_set: [ephemerons, 'ephemerons.set'],
  weak_data: [ephemerons, 'ephemerons.data'],
  weak_store: [ephemerons, 'ephemerons.store'],
  weak_blit: [ephemerons, 'ephemerons.blit'],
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
  getenv: bytes => {
    const value = globalThis.process?.env?.[new TextDecoder().decode(bytes)];
    return value == null ? null : new TextEncoder().encode(value);
  },
  argc: () => node ? process.argv.length - 1 : 1,
  argv: i => new TextEncoder().encode(node ? process.argv[i + 1] : file),
  time: () => performance.now() / 1000,
  randomWord: () => crypto.getRandomValues(new Int32Array(1))[0],
  md5: [digest, 'digest'],
  regular: bytes => require('node:fs').statSync(Buffer.from(bytes)).isFile(),
  asin: 'Math.asin',
  atan2: 'Math.atan2',
  sin: 'Math.sin',
  cos: 'Math.cos',
  ...Object.fromEntries(['acos','atan','ceil','cosh','exp','floor','log','log10','sinh','tan','tanh',
    'acosh','asinh','atanh','cbrt','expm1','log1p','log2','trunc','hypot'].map(k => [k, `Math.${k}`])),
  pow: [power, 'power'],
  erf: [errorFunctions, 'errorFunctions.erf'],
  erfc: [errorFunctions, 'errorFunctions.erfc'],
  ldexp_float_unboxed: [exactArithmetic, (x, n) => exactArithmetic.ldexp(x, Number(n))],
  fma: [exactArithmetic, 'exactArithmetic.fma'],
  exp2: x => 2 ** x,
  round: x => {
    const integral = Math.trunc(x);
    return Math.abs(x - integral) < 0.5 ? integral : integral + Math.sign(x);
  },
  nextafter: (x, y) => {
    if (Number.isNaN(x) || Number.isNaN(y)) return NaN;
    if (x === y) return y;
    if (x === 0) return Math.sign(y) * Number.MIN_VALUE;
    const bits = new DataView(new ArrayBuffer(8));
    bits.setFloat64(0, x);
    bits.setBigUint64(0, bits.getBigUint64(0) + ((y > x) === (x > 0) ? 1n : -1n));
    return bits.getFloat64(0);
  },
  frexp: x => {
    if (x === 0 || !Number.isFinite(x)) return [x, 0];
    const e = Math.floor(Math.log2(Math.abs(x)));
    const m = e === 1024 ? x / (2 ** 1023) / 2 : x / 2 ** e;
    return Math.abs(m) < 1 ? [m, e] : [m / 2, e + 1];
  },
  modf: x => {
    const whole = Math.trunc(x);
    return [x === whole ? 0 * Math.sign(x) : x - whole, whole];
  },
  fmod: (a, b) => a % b,
  parse: (bytes, width) => {
    const invalid = [0n, 1];
    const limit = 1n << BigInt(width - 1);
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
      if (n >= 2n * limit) return invalid;
    }
    if (sign === '-') n = -n;
    if (!prefix && (n < -limit || n >= limit)) return invalid;
    return [BigInt.asIntN(width, n), 0];
  },
  parseFloat: bytes => {
    const text = new TextDecoder().decode(bytes).replaceAll('_', '');
    const hex = /^([+-]?)0x([0-9a-f]*)(?:\.([0-9a-f]*))?(?:p([+-]?\d+))?$/i.exec(text);
    if (hex) {
      const [, sign, whole, fraction = '', power = '0'] = hex;
      if (!whole && !fraction) return [0, 1];
      const direction = sign === '-' ? -1 : 1;
      const m = BigInt('0x' + whole + fraction);
      const exponent = Number(power) - 4 * fraction.length;
      const length = m.toString(2).length;
      if (!m || length + exponent < -1074) return [direction * 0, 0];
      if (length + exponent > 1024) return [direction * Infinity, 0];
      const shift = Math.max(0, length - 53, -1074 - exponent);
      const unit = 1n << BigInt(shift);
      let n = m / unit;
      const tail = 2n * (m % unit);
      if (tail > unit || (tail === unit && (n & 1n))) n++;
      return [direction * Number(n) * 2 ** (exponent + shift), 0];
    }
    if (/^\s*[+-]?nan$/i.test(text)) return [text.includes('-') ? -NaN : NaN, 0];
    if (/^\s*[+-]?inf(inity)?$/i.test(text)) return [text.includes('-') ? -Infinity : Infinity, 0];
    if (!/^\s*[+-]?(\d+\.?\d*|\.\d+)(e[+-]?\d+)?$/i.test(text)) return [0, 1];
    return [Number(text), 0];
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
  formatFloat: (fmt, bits) => {
    const [, flags, width, places, code] = /^%([-+ #0]*)(\d*)(?:\.(\d*))?([efgEFG])$/.exec(new TextDecoder().decode(fmt));
    const sign = bits < 0n ? '-' : flags.includes('+') ? '+' : flags.includes(' ') ? ' ' : '';
    const exp = Number((bits >> 52n) & 2047n);
    let m = bits & ((1n << 52n) - 1n);
    let digits;
    if (exp === 2047) digits = m ? 'nan' : 'inf';
    else {
      if (exp) m += 1n << 52n;
      const shift = (exp || 1) - 1075;
      const exact = (shift < 0 ? m * 5n ** BigInt(-shift) : m << BigInt(shift)).toString();
      const kind = code.toLowerCase();
      const prec = places === undefined ? 6 : Number(places);
      let point = m ? exact.length + Math.min(shift, 0) : 1;
      const n = kind === 'f' ? point + prec : kind === 'e' ? prec + 1 : Math.max(prec, 1);
      let s = exact.slice(0, Math.max(0, n)).padEnd(n, '0') || '0';
      if (exact[n] > '5' || (exact[n] === '5' && (Number(s.at(-1)) % 2 || /[1-9]/.test(exact.slice(n + 1))))) {
        s = (BigInt(s) + 1n).toString();
        if (s.length > n) {
          point++;
          if (kind !== 'f') s = s.slice(0, n);
        }
      }
      const scientific = kind === 'e' || (kind === 'g' && (point < -3 || point > n));
      const pivot = scientific ? 1 : point;
      const whole = pivot <= 0 ? '0' : s.slice(0, pivot);
      let decimal = '0'.repeat(Math.max(-pivot, 0)) + s.slice(Math.max(pivot, 0));
      if (kind === 'f') decimal = decimal.slice(0, prec);
      if (kind === 'g' && !flags.includes('#')) decimal = decimal.replace(/0+$/, '');
      digits = whole + (decimal || flags.includes('#') ? '.' + decimal : '');
      if (scientific) digits += (point < 1 ? 'e-' : 'e+') + String(Math.abs(point - 1)).padStart(2, '0');
    }
    if (code === code.toUpperCase()) digits = digits.toUpperCase();
    if (flags.includes('0') && !flags.includes('-') && exp !== 2047) digits = digits.padStart(width - sign.length, '0');
    const text = sign + digits;
    return new TextEncoder().encode(flags.includes('-') ? text.padEnd(width) : text.padStart(width));
  },
  hexFloat: (bits, precision, style) => {
    const sign = bits < 0n ? '-' : style === 43 ? '+' : style === 32 ? ' ' : '';
    const exp = Number((bits >> 52n) & 2047n);
    let m = bits & ((1n << 52n) - 1n);
    const encode = s => new TextEncoder().encode(sign + s);
    if (exp === 2047) return encode(m ? 'nan' : 'infinity');
    const power = exp ? exp - 1023 : m ? -1022 : 0;
    if (exp) m += 1n << 52n;
    if (precision >= 0 && precision < 13) {
      const unit = 1n << BigInt(52 - 4 * precision);
      const tail = m % unit;
      m -= tail;
      if (2n * tail > unit || (2n * tail === unit && (m & unit))) m += unit;
    }
    const digits = m.toString(16).padStart(14, '0');
    const fraction = precision < 0 ? digits.slice(1).replace(/0+$/, '') : digits.slice(1, precision + 1).padEnd(precision, '0');
    return encode('0x' + digits[0] + (fraction ? '.' + fraction : '') + 'p' + (power >= 0 ? '+' : '') + power);
  },
  buffer: () => ({ bytes: new Uint8Array(65536), length: 0 }),
  append: (buffer, bytes) => {
    const size = buffer.length + bytes.length;
    if (size > buffer.bytes.length) {
      const larger = new Uint8Array(size);
      larger.set(buffer.bytes);
      buffer.bytes = larger;
    }
    buffer.bytes.set(bytes, buffer.length);
    buffer.length = size;
    return size >= 65536;
  },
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
    const bytes = buffer.bytes.subarray(0, buffer.length);
    if (node) {
      const fs = require('node:fs');
      let pos = 0;
      while (pos < bytes.length) pos += fs.writeSync(fd, bytes, pos, bytes.length - pos);
    } else {
      const text = new TextDecoder().decode(bytes);
      if (fd === 2) console.error(text);
      else console.log(text);
    }
    buffer.length = 0;
  },
};
