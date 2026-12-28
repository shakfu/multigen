"""C685: a NamedTuple that may be None, read by position and by name."""

from typing import NamedTuple


class A(NamedTuple):
    x: int


def f(n: int) -> A | None:
    return A(n) if n else None


a = f(1)
print(a[0], a.x)
b = f(0)
try:
    print(b[0])
except TypeError as e:
    print(e)
try:
    (y,) = b
except TypeError as e:
    print(e)
try:
    print(b.x)
except Exception as e:
    print(e)
