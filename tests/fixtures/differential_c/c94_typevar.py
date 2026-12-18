"""C94: TypeVar generics are refused by name, not as an unannotated global."""

from typing import TypeVar

T = TypeVar("T")


def first(xs: list[T]) -> T:
    return xs[0]


def main() -> int:
    ints: list[int] = [3, 1]
    print(first(ints))
    return 0


if __name__ == "__main__":
    main()
