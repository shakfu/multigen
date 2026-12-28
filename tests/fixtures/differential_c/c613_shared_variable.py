"""C613: a pair of closures shares one variable."""

from typing import Callable


def make() -> tuple[Callable[[], int], Callable[[int], None]]:
    value = 0

    def get() -> int:
        return value

    def put(n: int) -> None:
        nonlocal value
        value = n

    return get, put


def stack() -> tuple[Callable[[str], None], Callable[[], str]]:
    items: list[str] = []

    def push(s: str) -> None:
        items.append(s)

    def pop() -> str:
        return items.pop() if items else "empty"

    return push, pop


def main() -> None:
    get, put = make()
    print(get())
    put(5)
    print(get())
    push, pop = stack()
    push("a")
    push("b")
    print(pop(), pop(), pop())
    g2, p2 = make()
    p2(9)
    print(get(), g2())


main()
