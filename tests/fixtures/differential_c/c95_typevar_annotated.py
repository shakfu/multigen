"""C95: an annotated TypeVar is refused by name, not as a module constant."""

from typing import TypeVar

T: TypeVar = TypeVar("T")


def first(xs: list[T]) -> T:
    return xs[0]


def main() -> int:
    ints: list[int] = [3, 1]
    print(first(ints))
    return 0


if __name__ == "__main__":
    main()
