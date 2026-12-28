"""C650: a nested function that reads a variable before it has a value raises NameError."""

from typing import Callable


def a(n: int) -> int:
    def g() -> int:
        return v + 1

    if n > 0:
        v = n
    return g()


def b(n: int) -> list[int]:
    fs: list[Callable[[], int]] = []

    def g() -> int:
        return v * 2

    fs.append(g)
    fs.append(lambda: v + w)
    out: list[int] = []
    for i in range(n):
        v = i
        w = i * 10
        for f in fs:
            out.append(f())
    if n == 0:
        out.append(fs[n]())
    return out


def c(n: int) -> int:
    def even(k: int) -> bool:
        return k == 0 or odd(k - 1)

    def odd(k: int) -> bool:
        return k != 0 and even(k - 1)

    return 1 if even(n) else 0


def d(n: int) -> int:
    total: int

    def put() -> None:
        nonlocal total
        total = 5

    if n:
        put()
    total += 1 if n > 5 else 0
    total = total + 1
    return total


def e(n: int) -> int:
    def early() -> int:
        return late()

    if n == 0:
        return early()

    def late() -> int:
        return 3

    return early()


for f in [a, c, d, e]:
    for n in [1, 0]:
        try:
            print(f(n))
        except UnboundLocalError as x:
            print("local", x)
        except NameError as x:
            print("name", x)
try:
    print(b(2))
    print(b(0))
except NameError as x:
    print("name", x)
