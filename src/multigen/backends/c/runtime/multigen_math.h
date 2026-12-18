/**
 * MultiGen Runtime Library - Python math module.
 *
 * Each function follows CPython's error rules: a domain error raises ValueError,
 * and a range error stops the program as the integer overflow contract does.
 */

#ifndef MULTIGEN_MATH_H
#define MULTIGEN_MATH_H

#include <math.h>

/* One-argument float functions, with whether a finite argument can overflow to infinity. */
#define MGEN_MATH_UNARY(X) \
    X(sqrt, 0) X(exp, 1) X(exp2, 1) X(expm1, 1) X(log2, 0) X(log10, 0) X(log1p, 0) \
    X(sin, 0) X(cos, 0) X(tan, 0) X(asin, 0) X(acos, 0) X(atan, 0) \
    X(sinh, 1) X(cosh, 1) X(tanh, 0) X(asinh, 0) X(acosh, 0) X(atanh, 0) \
    X(fabs, 0) X(cbrt, 0)

/* Two-argument float functions under the same rules. */
#define MGEN_MATH_BINARY(X) X(atan2) X(copysign) X(fmod)

#define MGEN_MATH_DECLARE_UNARY(name, can_overflow) double multigen_math_##name(double x);
#define MGEN_MATH_DECLARE_BINARY(name) double multigen_math_##name(double x, double y);
MGEN_MATH_UNARY(MGEN_MATH_DECLARE_UNARY)
MGEN_MATH_BINARY(MGEN_MATH_DECLARE_BINARY)
#undef MGEN_MATH_DECLARE_UNARY
#undef MGEN_MATH_DECLARE_BINARY

double multigen_math_log(double x);
double multigen_math_log_base(double x, double base);
double multigen_math_pow(double x, double y);
double multigen_math_hypot(double x, double y);
double multigen_math_degrees(double x);
double multigen_math_radians(double x);
long long multigen_math_floor(double x);
long long multigen_math_ceil(double x);
long long multigen_math_trunc(double x);
long long multigen_math_gcd(long long a, long long b);
long long multigen_math_isqrt(long long n);
long long multigen_math_factorial(long long n);

#endif /* MULTIGEN_MATH_H */
