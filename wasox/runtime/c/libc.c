#include <math.h>
#include <stdio.h>
#include <stdlib.h>

static double nan_sign(double r, double sign) { return isnan(r) ? copysign(r, sign) : r; }

#define UNARY(name, domain) \
  __attribute__((export_name(#name))) double wasox_##name(double x) { \
    return nan_sign(name(x), isnan(x) ? x : domain); }

UNARY(sin, -1) UNARY(cos, -1) UNARY(tan, -1) UNARY(asin, 1) UNARY(acos, 1) UNARY(atan, -1)
UNARY(sinh, -1) UNARY(cosh, -1) UNARY(tanh, -1) UNARY(asinh, -1) UNARY(acosh, -1) UNARY(atanh, -1)
UNARY(exp, -1) UNARY(exp2, -1) UNARY(expm1, -1) UNARY(log, -1) UNARY(log2, -1) UNARY(log10, 1)
UNARY(log1p, -1) UNARY(cbrt, -1) UNARY(erf, -1) UNARY(erfc, -1)

__attribute__((export_name("atan2"))) double wasox_atan2(double y, double x) {
  return nan_sign(atan2(y, x), isnan(x) ? x : isnan(y) ? y : -1);
}

__attribute__((export_name("hypot"))) double wasox_hypot(double x, double y) {
  return nan_sign(hypot(x, y), isnan(x) ? x : isnan(y) ? y : -1);
}

__attribute__((export_name("pow"))) double wasox_pow(double x, double y) { return pow(x, y); }

__attribute__((export_name("fma"))) double wasox_fma(double x, double y, double z) {
  return nan_sign(fma(x, y, z), isnan(y) ? y : isnan(x) ? x : isnan(z) ? z : -1);
}

__attribute__((export_name("format_float")))
int wasox_format_float(char *buf, int size, const char *format, double x) {
  return snprintf(buf, size, format, x);
}

__attribute__((export_name("parse_float")))
int wasox_parse_float(const char *s, int length, double *out) {
  char *end;
  if (length == 0) return 1;
  *out = strtod(s, &end);
  return end != s + length;
}

static void put(char *buf, int size, int *at, char c) {
  if (*at < size) buf[*at] = c;
  ++*at;
}

__attribute__((export_name("hex_float")))
int wasox_hex_float(char *buf, int size, unsigned long long bits, int precision, int style) {
  const char *sign = bits >> 63 ? "-" : style == '+' ? "+" : style == ' ' ? " " : "";
  int exponent = (bits >> 52) & 2047;
  unsigned long long m = bits & ((1ULL << 52) - 1);
  if (exponent == 2047) return snprintf(buf, size, "%s%s", sign, m ? "nan" : "infinity");
  int power = exponent ? exponent - 1023 : m ? -1022 : 0;
  if (exponent) m |= 1ULL << 52;
  if (precision >= 0 && precision < 13) {
    unsigned long long unit = 1ULL << (52 - 4 * precision), tail = m % unit;
    m -= tail;
    if (2 * tail > unit || (2 * tail == unit && (m & unit))) m += unit;
  }
  char digits[16];
  snprintf(digits, sizeof digits, "%014llx", m);
  int shown = 13;
  if (precision < 0) while (shown > 0 && digits[shown] == '0') shown--;
  else if (precision < shown) shown = precision;
  int width = precision < 0 ? shown : precision, at = 0;
  for (const char *c = sign; *c; c++) put(buf, size, &at, *c);
  put(buf, size, &at, '0');
  put(buf, size, &at, 'x');
  put(buf, size, &at, digits[0]);
  if (width) put(buf, size, &at, '.');
  for (int i = 0; i < width; i++) put(buf, size, &at, i < shown ? digits[i + 1] : '0');
  char tail[16];
  snprintf(tail, sizeof tail, "p%+d", power);
  for (const char *c = tail; *c; c++) put(buf, size, &at, *c);
  return at;
}
