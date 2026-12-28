"""C610: decorators that are functions of the module, with nonlocal state."""

from typing import Callable


def twice(f: Callable[[int], int]) -> Callable[[int], int]:
    def inner(x: int) -> int:
        return f(f(x))

    return inner


def logged(f: Callable[[int], int]) -> Callable[[int], int]:
    count = 0

    def wrapper(x: int) -> int:
        nonlocal count
        count += 1
        r = f(x)
        print("call", count, x, r)
        return r

    return wrapper


@logged
def square(x: int) -> int:
    return x * x


@twice
@logged
def inc(x: int) -> int:
    return x + 1


def main() -> None:
    print(square(3) + square(4))
    print(inc(5))
    print(twice(square)(2))
    print(twice(twice(lambda v: v + 3))(0))


main()
