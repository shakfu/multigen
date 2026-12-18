/**
 * MultiGen Runtime Library - Python math module.
 */

#include "multigen_math.h"
#include "multigen_error_handling.h"
#include "multigen_python_ops.h"
#include <limits.h>

/* CPython's math_1 and math_2: NaN from non-NaN input is a domain error;
   infinity from finite input is a range error where the function can overflow, else a domain error. */
static double checked(double r, int finite_in, int nan_in, int can_overflow) {
    if (isnan(r) && !nan_in) {
        mgen_throw(MGEN_ERROR_VALUE, "math domain error");
    }
    if (isinf(r) && finite_in) {
        if (can_overflow) {
            mgen_overflow("math range error");
        }
        mgen_throw(MGEN_ERROR_VALUE, "math domain error");
    }
    return r;
}

#define MGEN_MATH_DEFINE_UNARY(name, can_overflow) \
    double multigen_math_##name(double x) { return checked(name(x), isfinite(x), isnan(x), can_overflow); }
#define MGEN_MATH_DEFINE_BINARY(name)                                                            \
    double multigen_math_##name(double x, double y) {                                           \
        return checked(name(x, y), isfinite(x) && isfinite(y), isnan(x) || isnan(y), 0);         \
    }
MGEN_MATH_UNARY(MGEN_MATH_DEFINE_UNARY)
MGEN_MATH_BINARY(MGEN_MATH_DEFINE_BINARY)

double multigen_math_log(double x) {
    return checked(log(x), isfinite(x), isnan(x), 0);
}

double multigen_math_log_base(double x, double base) {
    double num = multigen_math_log(x);
    double den = multigen_math_log(base);
    if (den == 0.0) {
        mgen_throw(MGEN_ERROR_ZERO_DIVISION, "float division by zero");
    }
    return num / den;
}

/* Unlike **, math.pow reports 0.0 to a negative power and complex results as domain errors. */
double multigen_math_pow(double x, double y) {
    double r = pow(x, y);
    if (isfinite(x) && isfinite(y)) {
        if (isnan(r) || (x == 0.0 && y < 0.0)) {
            mgen_throw(MGEN_ERROR_VALUE, "math domain error");
        }
        if (isinf(r)) {
            mgen_overflow("math range error");
        }
    }
    return r;
}

double multigen_math_hypot(double x, double y) {
    return hypot(x, y);
}

/* CPython's constants, so results round identically. */
double multigen_math_degrees(double x) {
    return x * (180.0 / 3.141592653589793);
}

double multigen_math_radians(double x) {
    return x * (3.141592653589793 / 180.0);
}

long long multigen_math_floor(double x) {
    return multigen_float_to_int(floor(x));
}

long long multigen_math_ceil(double x) {
    return multigen_float_to_int(ceil(x));
}

long long multigen_math_trunc(double x) {
    return multigen_float_to_int(x);
}

long long multigen_math_gcd(long long a, long long b) {
    unsigned long long x = a < 0 ? -(unsigned long long)a : (unsigned long long)a;
    unsigned long long y = b < 0 ? -(unsigned long long)b : (unsigned long long)b;
    while (y != 0) {
        unsigned long long t = x % y;
        x = y;
        y = t;
    }
    if (x > (unsigned long long)LLONG_MAX) {
        mgen_overflow("int result of gcd() needs more than 64 bits");
    }
    return (long long)x;
}

long long multigen_math_isqrt(long long n) {
    if (n < 0) {
        mgen_throw(MGEN_ERROR_VALUE, "isqrt() argument must be nonnegative");
    }
    long long r = (long long)sqrt((double)n);
    /* The double estimate can be off by one either way near 2**63. */
    while (r > 0 && r > n / r) {
        r--;
    }
    while (r + 1 <= n / (r + 1)) {
        r++;
    }
    return r;
}

long long multigen_math_factorial(long long n) {
    if (n < 0) {
        mgen_throw(MGEN_ERROR_VALUE, "factorial() not defined for negative values");
    }
    if (n > 20) {
        mgen_overflow("int result of factorial() needs more than 64 bits");
    }
    long long r = 1;
    for (long long i = 2; i <= n; i++) {
        r *= i;
    }
    return r;
}
