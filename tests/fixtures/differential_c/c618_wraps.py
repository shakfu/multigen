"""C618: a decorator that uses functools.wraps."""

from collections.abc import Callable
from functools import wraps


def trace(f: Callable[[int, int], int]) -> Callable[[int, int], int]:
    @wraps(f)
    def inner(a: int, b: int) -> int:
        print("in", a, b)
        return f(a, b)

    return inner


@trace
def gcd(a: int, b: int) -> int:
    return a if b == 0 else gcd(b, a % b)


print(gcd(12, 18))
