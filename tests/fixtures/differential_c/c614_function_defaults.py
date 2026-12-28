"""C614: a lambda or function as a default value, and lambdas of the module."""

from typing import Callable


def run(f: Callable[[int], int] = lambda x: x + 1, n: int = 3) -> int:
    return f(n)


def neg(x: int) -> int:
    return -x


def run2(n: int, f: Callable[[int], int] = neg) -> int:
    return f(n)


square = lambda x: x * x
name: Callable[[str], str] = lambda s: "<" + s + ">"
print(run(), run(square), run2(4), run2(4, square), square(9), name("a"))
swap = lambda a, b: (b, a)
print(swap(1, "x"))
