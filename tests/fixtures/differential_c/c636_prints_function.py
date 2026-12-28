"""C636: printing a function."""

from typing import Callable


def main() -> None:
    f: Callable[[int], int] = lambda x: x + 1
    print(f)


main()
