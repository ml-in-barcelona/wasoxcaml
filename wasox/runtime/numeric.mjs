export function exactArithmetic() {
  const view = new DataView(new ArrayBuffer(8));

  function bitsOfFloat(x) {
    view.setFloat64(0, x);
    return view.getBigUint64(0);
  }

  function decompose(x) {
    const bits = bitsOfFloat(x);
    const exponent = Number((bits >> 52n) & 0x7ffn);
    const fraction = bits & 0xfffffffffffffn;
    return exponent === 0
      ? [fraction, -1074]
      : [fraction | 0x10000000000000n, exponent - 1075];
  }

  function divideHalfEven(n, d) {
    const q = n / d;
    const twice = (n % d) * 2n;
    return twice > d || (twice === d && (q & 1n)) ? q + 1n : q;
  }
  function ldexp(x, n) {
    if (n > 1023) {
      x *= 2 ** 1023;
      n -= 1023;
      if (n > 1023) {
        x *= 2 ** 1023;
        n = Math.min(n - 1023, 1023);
      }
    } else if (n < -1022) {
      x *= 2 ** -969;
      n += 969;
      if (n < -1022) {
        x *= 2 ** -969;
        n = Math.max(n + 969, -1022);
      }
    }
    return x * 2 ** n;
  }

  function floatOfExact(n, exponent) {
    const negative = n < 0n;
    const magnitude = negative ? -n : n;
    const bits = magnitude.toString(2).length;
    const shift = Math.max(bits - 53, -1074 - exponent, 0);
    const rounded = divideHalfEven(magnitude, 1n << BigInt(shift));
    const x = ldexp(Number(rounded), exponent + shift);
    return negative ? -x : x;
  }

  function fma(x, y, z) {
    if (!Number.isFinite(x) || !Number.isFinite(y) || x === 0 || y === 0) {
      return x * y + z;
    }
    if (!Number.isFinite(z)) return z;
    if (z === 0) return x * y;
    const [mx, ex] = decompose(x);
    const [my, ey] = decompose(y);
    const [mz, ez] = decompose(z);
    const product = (x < 0) !== (y < 0) ? -(mx * my) : mx * my;
    const addend = z < 0 ? -mz : mz;
    const exponent = Math.min(ex + ey, ez);
    const sum = (product << BigInt(ex + ey - exponent))
      + (addend << BigInt(ez - exponent));
    return sum === 0n ? 0 : floatOfExact(sum, exponent);
  }
  return { ldexp, fma };
}

export function errorFunctions() {
  const view = new DataView(new ArrayBuffer(8));
  function polynomial(x, coefficients) {
    return coefficients.reduceRight((sum, c) => sum * x + c, 0);
  }

  /*
   * erf and erfc are ported from fdlibm's s_erf.c:
   * ====================================================
   * Copyright (C) 1993 by Sun Microsystems, Inc. All rights reserved.
   *
   * Developed at SunPro, a Sun Microsystems, Inc. business.
   * Permission to use, copy, modify, and distribute this
   * software is freely granted, provided that this notice
   * is preserved.
   * ====================================================
   */
  const erfSmallP = [
    1.28379167095512558561e-01, -3.25042107247001499370e-01,
    -2.84817495755985104766e-02, -5.77027029648944159157e-03,
    -2.37630166566501626084e-05,
  ];
  const erfSmallQ = [
    1, 3.97917223959155352819e-01, 6.50222499887672944485e-02,
    5.08130628187576562776e-03, 1.32494738004321644526e-04,
    -3.96022827877536812320e-06,
  ];
  const erfMiddleP = [
    -2.36211856075265944077e-03, 4.14856118683748331666e-01,
    -3.72207876035701323847e-01, 3.18346619901161753674e-01,
    -1.10894694282396677476e-01, 3.54783043256182359371e-02,
    -2.16637559486879084300e-03,
  ];
  const erfMiddleQ = [
    1, 1.06420880400844228286e-01, 5.40397917702171048937e-01,
    7.18286544141962662868e-02, 1.26171219808761642112e-01,
    1.36370839120290507362e-02, 1.19844998467991074170e-02,
  ];
  const erfcNearP = [
    -9.86494403484714822705e-03, -6.93858572707181764372e-01,
    -1.05586262253232909814e+01, -6.23753324503260060396e+01,
    -1.62396669462573470355e+02, -1.84605092906711035994e+02,
    -8.12874355063065934246e+01, -9.81432934416914548592e+00,
  ];
  const erfcNearQ = [
    1, 1.96512716674392571292e+01, 1.37657754143519042600e+02,
    4.34565877475229228821e+02, 6.45387271733267880336e+02,
    4.29008140027567833386e+02, 1.08635005541779435134e+02,
    6.57024977031928170135e+00, -6.04244152148580987438e-02,
  ];
  const erfcFarP = [
    -9.86494292470009928597e-03, -7.99283237680523006574e-01,
    -1.77579549177547519889e+01, -1.60636384855821916062e+02,
    -6.37566443368389627722e+02, -1.02509513161107724954e+03,
    -4.83519191608651397019e+02,
  ];
  const erfcFarQ = [
    1, 3.03380607434824582924e+01, 3.25792512996573918826e+02,
    1.53672958608443695994e+03, 3.19985821950859553908e+03,
    2.55305040643316442583e+03, 4.74528541206955367215e+02,
    -2.24409524465858183362e+01,
  ];

  function erfcTail(x) {
    if (x < 1.25) {
      const s = x - 1;
      return 1 - 8.45062911510467529297e-01
        - polynomial(s, erfMiddleP) / polynomial(s, erfMiddleQ);
    }
    const s = 1 / (x * x);
    const near = x < 1 / 0.35;
    const r = polynomial(s, near ? erfcNearP : erfcFarP)
      / polynomial(s, near ? erfcNearQ : erfcFarQ);
    view.setFloat64(0, x);
    view.setUint32(4, 0);
    const z = view.getFloat64(0);
    return Math.exp(-z * z - 0.5625) * Math.exp((z - x) * (z + x) + r) / x;
  }

  function erfSmall(x) {
    const z = x * x;
    return x * (polynomial(z, erfSmallP) / polynomial(z, erfSmallQ));
  }

  function erf(x) {
    const magnitude = Math.abs(x);
    if (Number.isNaN(x)) return x;
    if (magnitude < 2 ** -28) return 0.125 * (8 * x + 1.02703333676410069053 * x);
    if (magnitude < 0.84375) return x + erfSmall(x);
    const y = magnitude < 6 ? 1 - erfcTail(magnitude) : 1;
    return x < 0 ? -y : y;
  }

  function erfc(x) {
    const magnitude = Math.abs(x);
    if (Number.isNaN(x)) return x;
    if (magnitude < 0.84375) {
      if (x < 0.25) return 1 - (x + erfSmall(x));
      return 0.5 - (x - 0.5 + erfSmall(x));
    }
    if (magnitude < 28) return x < 0 ? 2 - erfcTail(magnitude) : erfcTail(x);
    return x < 0 ? 2 : 0;
  }
  return { erf, erfc };
}

export function power() {
  const view = new DataView(new ArrayBuffer(8));
  const logTable = Array.from({ length: 183 }, (_, j) => {
    if (j < 90) return undefined;
    const ratio = (BigInt(128 - j) << 120n) / BigInt(128 + j);
    let sum = 0n;
    for (let term = 2n * ratio, n = 1n; term !== 0n; n += 2n) {
      sum += term / n;
      term = (((term * ratio) >> 120n) * ratio) / (1n << 120n);
    }
    const high = Number(sum) * 2 ** -120;
    return [high, Number(sum - BigInt(high * 2 ** 120)) * 2 ** -120];
  });

  function productError(x, y, product) {
    const xs = x * 134217729;
    const ys = y * 134217729;
    const xh = xs - (xs - x);
    const yh = ys - (ys - y);
    const xl = x - xh;
    const yl = y - yh;
    return ((xh * yh - product) + xh * yl + xl * yh) + xl * yl;
  }

  function sumError(x, y, sum) {
    const rounded = sum - x;
    return (x - (sum - rounded)) + (y - rounded);
  }

  let logRemainder = 0;

  function preciseLog(x) {
    let k = 0;
    if (x < 2 ** -1022) {
      x *= 2 ** 54;
      k = -54;
    }
    view.setFloat64(0, x);
    const word = view.getInt32(0);
    const halve = (word & 0xfffff) > 0x6a09e ? 1 : 0;
    k += (word >> 20) - 1023 + halve;
    view.setInt32(0, (word & 0xfffff) | ((1023 - halve) << 20));
    const z = view.getFloat64(0);
    view.setInt32(4, 0);
    const zh = view.getFloat64(0);
    const j = Math.round(128 / z);
    const a = zh * (j / 128) - 1;
    const b = (z - zh) * (j / 128);
    const r = a + b;
    const rLow = sumError(a, b, r);
    const square = r * r;
    const tail = r * square * (1 / 3 - r * (1 / 4 - r * (1 / 5 - r * (1 / 6
      - r * (1 / 7 - r * (1 / 8 - r * (1 / 9 - r / 10)))))));
    const [c, cLow] = logTable[j];
    const n = k * 6.93147180369123816490e-01;
    const s1 = n + c;
    const s2 = s1 + r;
    const s3 = s2 - square / 2;
    const low = sumError(n, c, s1) + sumError(s1, r, s2)
      + sumError(s2, -square / 2, s3)
      + (tail + rLow - r * rLow - productError(r, r, square) / 2
        + cLow + k * 1.90821492927058770002e-10);
    const high = s3 + low;
    logRemainder = low - (high - s3);
    return high;
  }

  function pow(x, y) {
    if (x === 1 || (x === -1 && Math.abs(y) === Infinity)) return 1;
    const estimate = x ** y;
    const magnitude = Math.abs(estimate);
    if (y === 0 || !(magnitude >= 2 ** -1022 && magnitude < Infinity)) {
      return estimate;
    }
    const log = preciseLog(Math.abs(x));
    const product = y * log;
    const low = productError(y, log, product) + y * logRemainder;
    const error = product - preciseLog(magnitude) + (low - logRemainder);
    return estimate + estimate * error;
  }
  return pow;
}

export function digest() {
  const md5Shifts = [[7, 12, 17, 22], [5, 9, 14, 20], [4, 11, 16, 23], [6, 10, 15, 21]];
  const md5Constants = Array.from({ length: 64 }, (_, i) =>
    Math.floor(Math.abs(Math.sin(i + 1)) * 2 ** 32) | 0);

  function md5(input) {
    const length = input.length;
    const message = new Uint8Array((((length + 8) >> 6) + 1) << 6);
    message.set(input);
    message[length] = 0x80;
    const words = new DataView(message.buffer);
    words.setUint32(message.length - 8, length << 3, true);
    words.setUint32(message.length - 4, length >>> 29, true);
    const state = [0x67452301, 0xefcdab89 | 0, 0x98badcfe | 0, 0x10325476];
    for (let block = 0; block < message.length; block += 64) {
      let [a, b, c, d] = state;
      for (let i = 0; i < 64; i++) {
        const round = i >> 4;
        let f;
        let k;
        if (round === 0) [f, k] = [(b & c) | (~b & d), i];
        else if (round === 1) [f, k] = [(d & b) | (~d & c), (5 * i + 1) & 15];
        else if (round === 2) [f, k] = [b ^ c ^ d, (3 * i + 5) & 15];
        else [f, k] = [c ^ (b | ~d), (7 * i) & 15];
        const sum = (a + f + md5Constants[i] + words.getInt32(block + 4 * k, true)) | 0;
        const shift = md5Shifts[round][i & 3];
        [a, d, c, b] = [d, c, b, (b + ((sum << shift) | (sum >>> (32 - shift)))) | 0];
      }
      state[0] = (state[0] + a) | 0;
      state[1] = (state[1] + b) | 0;
      state[2] = (state[2] + c) | 0;
      state[3] = (state[3] + d) | 0;
    }
    const digest = new DataView(new ArrayBuffer(16));
    state.forEach((word, i) => digest.setInt32(4 * i, word, true));
    return new Uint8Array(digest.buffer);
  }
  return md5;
}
