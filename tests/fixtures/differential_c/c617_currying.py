"""C617: functions that take and return functions, three levels deep."""

from typing import Callable


def curry(f: Callable[[int, int], int]) -> Callable[[int], Callable[[int], int]]:
    return lambda a: lambda b: f(a, b)


def church(n: int) -> Callable[[Callable[[int], int]], Callable[[int], int]]:
    def outer(f: Callable[[int], int]) -> Callable[[int], int]:
        def inner(x: int) -> int:
            for _ in range(n):
                x = f(x)
            return x

        return inner

    return outer


def main() -> None:
    print(curry(lambda a, b: a * 10 + b)(3)(4))
    three = church(3)
    print(three(lambda v: v * 2)(1), church(2)(three(lambda v: v + 1))(0))
    adders = [curry(max)(i) for i in range(4)]
    print([a(2) for a in adders])


main()
