"""C645: a variable that holds a function or None, without an annotation."""

from typing import Callable


def one() -> int:
    return 1


def pick(n: int) -> Callable[[], int]:
    f = None
    if n > 0:
        f = one
    if f is None:
        return lambda: -1
    return f


def main() -> None:
    print(pick(1)(), pick(0)())
    g = pick(1)
    print(g())
    g = pick(0)
    print(g())
    table = {"a": one}
    h = table.get("a")
    if h is not None:
        print(h())
    h = table.get("b")
    print(h is None)
    n = 3

    def three() -> int:
        return n

    k = three
    print(k())
    k = one
    print(k())


main()
