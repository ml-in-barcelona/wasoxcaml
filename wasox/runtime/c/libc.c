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

__attribute__((export_name("format_float")))
int wasox_format_float(char *out, int size, const char *format, double x) {
  return snprintf(out, size, format, x);
}

__attribute__((export_name("strtod")))
double wasox_strtod(const char *s, char **end) { return strtod(s, end); }
