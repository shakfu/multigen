"""C620: is and == of functions, bound methods and lambdas."""

from typing import Callable


class C:
    def m(self) -> int:
        return 1


def a() -> int:
    return 1


def b() -> int:
    return 2


def twice(n: int) -> int:
    return n * 2


def inc(n: int) -> int:
    return n + 1


def main() -> None:
    c = C()
    m = c.m
    fs: list[Callable[[], int]] = [a, b, c.m, m, lambda: 3]
    for f in fs:
        for g in fs:
            print(f is g, f == g, f is not g, f != g, end=" ")
        print()
    for op in [twice, inc, abs]:
        print(op(-4))
    for name, op in [("twice", twice), ("inc", inc), ("neg", lambda x: -x)]:
        print(name, op(4))
    for name, op in {"twice": twice, "inc": inc}.items():
        print(name, op(5))
    table = {"t": twice}
    table["i"] = inc
    print(table["i"](1), len(table), "t" in table)
    chosen = twice if len(table) > 1 else inc
    print(chosen(10))
    chosen = inc
    print(chosen(10))


main()
