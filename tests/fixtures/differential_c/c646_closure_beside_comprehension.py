"""C646: a closure and comprehensions that use the same name."""

from typing import Callable


def main() -> None:
    x = 1
    fs: list[Callable[[], int]] = []
    ys = [x + 1 for x in range(3)]

    def g() -> int:
        return x

    fs.append(g)
    print(ys, [f() for f in fs], sorted([3, 1], key=lambda x: x * g()), [g() for x in range(2)])
    x = 7
    print(g(), {x: g() for x in range(2)}, [h() for h in [g, lambda: x]])


main()
