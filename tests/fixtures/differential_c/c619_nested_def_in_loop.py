"""C619: a nested function made in each pass of a loop."""

from typing import Callable


def main() -> None:
    fs: list[Callable[[], str]] = []
    for w in ["a", "b"]:
        up = w.upper()

        def show() -> str:
            return w + up

        fs.append(show)
        print(show())
    print([f() for f in fs])
    i = 0
    gs: list[Callable[[], int]] = []
    while i < 3:
        gs.append(lambda: i * i)
        i += 1
    print([g() for g in gs])
    for k in [lambda: 1, lambda: 2]:
        print(k())


main()
