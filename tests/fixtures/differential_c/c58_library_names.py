"""C58: functions and variables named like C library functions keep their Python meaning.

`def pow` replaced libm's pow for the runtime: 2.5 ** 2.0 printed 4.5. `def fabs` and `def sqrt` were
folded into gcc's builtins and never ran. `def printf` and `def strlen` failed to build.
"""


def pow(x: float, y: float) -> float:
    return x + y


def fabs(x: float) -> float:
    return x + 100.0


def printf(n: int) -> int:
    return n * 2


def strlen(s: str) -> int:
    return 7


def log(stdout: int, y0: int) -> int:
    exit: int = stdout + y0
    return exit


def main() -> int:
    a: float = 2.5
    print(pow(a, 1.0), fabs(a), a**2.0, a // 2.0, a % 2.0, abs(-a))
    print(printf(21), strlen("abc"), len("abc"), log(3, 4))
    return 0


if __name__ == "__main__":
    main()
