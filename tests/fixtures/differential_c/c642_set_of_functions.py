"""C642: a set of functions."""

from typing import Callable


def main() -> None:
    seen: set[Callable[[], int]] = set()
    seen.add(lambda: 1)
    print(len(seen))


main()
