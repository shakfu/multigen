"""C637: Callable[..., R]."""

from typing import Callable


def h(f: Callable[..., int]) -> int:
    return f(1)


print(h(lambda x: x))
