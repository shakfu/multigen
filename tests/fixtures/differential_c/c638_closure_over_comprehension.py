"""C638: a lambda reads a comprehension's variable."""

from typing import Callable


def main() -> None:
    fs: list[Callable[[], int]] = [lambda: i for i in range(3)]
    print([f() for f in fs])


main()
