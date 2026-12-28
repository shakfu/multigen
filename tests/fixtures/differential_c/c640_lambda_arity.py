"""C640: a lambda with more parameters than its type."""

from typing import Callable


def main() -> None:
    f: Callable[[int], int] = lambda a, b: a + b
    print(f(1))


main()
