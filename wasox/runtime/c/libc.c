#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#define UNARY(name) \
  __attribute__((export_name(#name))) double wasox_##name(double x) { return name(x); }
#define BINARY(name) \
  __attribute__((export_name(#name))) double wasox_##name(double x, double y) { return name(x, y); }

UNARY(sin) UNARY(cos) UNARY(tan) UNARY(asin) UNARY(acos) UNARY(atan)
UNARY(sinh) UNARY(cosh) UNARY(tanh) UNARY(asinh) UNARY(acosh) UNARY(atanh)
UNARY(exp) UNARY(exp2) UNARY(expm1) UNARY(log) UNARY(log2) UNARY(log10) UNARY(log1p)
UNARY(cbrt) UNARY(erf) UNARY(erfc)
BINARY(atan2) BINARY(pow) BINARY(hypot)

__attribute__((export_name("fma"))) double wasox_fma(double x, double y, double z) {
  return fma(x, y, z);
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
