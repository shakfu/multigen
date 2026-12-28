"""C641: a keyword argument for a function value."""

from typing import Callable


def main() -> None:
    f: Callable[[int], int] = lambda a: a + 1
    print(f(a=1))


main()
