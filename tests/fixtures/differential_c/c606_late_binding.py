"""C606: closures read a variable when they run; i=i copies it."""

from typing import Callable


def main() -> None:
    fs: list[Callable[[], int]] = []
    for i in range(3):
        fs.append(lambda: i)
    print([f() for f in fs])
    gs: list[Callable[[], int]] = []
    for i in range(3):
        gs.append(lambda i=i: i * 10)
    print([g() for g in gs])
    x = 1
    h: Callable[[int], int] = lambda y: x + y
    print(h(1))
    x = 10
    print(h(1))
    x += 5
    print(h(1), x)


main()
