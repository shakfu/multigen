"""C623: variables of three nested functions, and names that hide outer ones."""

from typing import Callable


def outer(n: int) -> list[int]:
    out: list[int] = []

    def level1(a: int) -> None:
        def level2(b: int) -> None:
            def level3(c: int) -> None:
                out.append(n * 1000 + a * 100 + b * 10 + c)

            level3(b + 1)

        level2(a + 1)
        level2(a + 2)

    level1(n)
    return out


def shadow() -> None:
    x = 1

    def f() -> int:
        x = 5
        return x

    def g(x: int) -> int:
        return x + 1

    print(x, f(), g(10), x, [x for x in range(3)], x)


def params(a: int, b: str) -> Callable[[], str]:
    a += 1

    def show() -> str:
        return b * a

    a += 1
    return show


print(outer(1))
shadow()
print(params(1, "z")())
