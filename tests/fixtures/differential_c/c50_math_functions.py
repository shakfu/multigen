"""C50: math functions return CPython's values and raise its ValueError and ZeroDivisionError.

`math.X` emitted the raw libm call: sqrt(-1.0) printed nan, floor() returned a float, and
`math.pi` emitted the field access `math.pi`.
"""

import math
from math import factorial, floor, log as ln, pi, sqrt


def values() -> None:
    x: float = 2.0
    n: int = 10
    print(math.sqrt(x), math.exp(1.0), math.log(x), math.log(8.0, 2.0), math.log10(1000.0), math.log2(n))
    print(math.sin(x), math.cos(x), math.tan(x), math.atan2(1.0, x), math.hypot(3.0, 4.0))
    print(math.fabs(-3), math.copysign(1.0, -0.0), math.fmod(-7.0, 3.0), math.pow(x, 10.0))
    print(math.degrees(pi), math.radians(180.0), math.cbrt(-8.0), math.expm1(1e-10), math.log1p(1e-10))
    print(math.floor(-2.5), math.ceil(2.1), math.trunc(-2.9), math.floor(n), floor(7.5) + 1)
    print(math.gcd(12, -18), math.isqrt(9223372036854775807), factorial(20), math.isqrt(n))
    print(math.pi, math.e, math.tau, math.inf, -math.inf, math.nan, math.exp(-1000.0))
    print(math.isnan(math.nan), math.isinf(-math.inf), math.isfinite(x), math.isnan(n))
    print(sqrt(16.0), ln(math.e), sqrt(-0.0), math.tanh(1000.0), math.hypot(1e308, 1e308))


def domain_errors() -> None:
    bad: list[float] = []
    bad.append(-1.0)
    bad.append(0.0)
    bad.append(2.0)
    for v in bad:
        try:
            print(math.sqrt(v))
        except ValueError:
            print("sqrt", v)
        try:
            print(math.log(v))
        except ValueError:
            print("log", v)
        try:
            print(math.asin(v))
        except ValueError:
            print("asin", v)


def more_domain_errors() -> None:
    try:
        print(math.fmod(1.0, 0.0))
    except ValueError:
        print("fmod")
    try:
        print(math.pow(0.0, -1.0))
    except ValueError:
        print("pow zero")
    try:
        print(math.pow(-8.0, 1.0 / 3.0))
    except ValueError:
        print("pow complex")
    try:
        print(math.sin(math.inf))
    except ValueError:
        print("sin inf")
    try:
        print(math.log(8.0, 1.0))
    except ZeroDivisionError:
        print("log base 1")


def int_domain_errors() -> None:
    try:
        print(math.floor(math.nan))
    except ValueError:
        print("floor nan")
    m: int = -1
    try:
        print(math.isqrt(m))
    except ValueError:
        print("isqrt")
    try:
        print(math.factorial(m))
    except ValueError:
        print("factorial")


def main() -> int:
    values()
    domain_errors()
    more_domain_errors()
    int_domain_errors()
    return 0


if __name__ == "__main__":
    main()
