"""C634: a decorator that is called with arguments."""

from typing import Callable


def repeat(n: int) -> Callable[[Callable[[str], None]], Callable[[str], None]]:
    def deco(f: Callable[[str], None]) -> Callable[[str], None]:
        def wrapper(s: str) -> None:
            for _ in range(n):
                f(s)

        return wrapper

    return deco


@repeat(3)
def hello(name: str) -> None:
    print("hello", name)


hello("x")
