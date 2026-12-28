"""C632: a nested function declares a global, and a parameter hides a builtin."""

from typing import Callable

x = 1


def f() -> Callable[[], int]:
    def g() -> int:
        global x
        x += 1
        return x

    return g


def shadowed(len: int) -> int:
    def h() -> int:
        return len + 1

    return h()


g = f()
print(g(), g(), x, shadowed(4))
