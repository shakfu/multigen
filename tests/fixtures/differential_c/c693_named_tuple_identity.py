"""C693: `is` between NamedTuples compares the objects, not their values."""

from typing import NamedTuple


class A(NamedTuple):
    n: int


def same(a: A, b: A) -> bool:
    return a is b


def main() -> None:
    a = A(1)
    b = a
    held = [a, A(1)]
    print(A(1) is A(1), a is b, a is not b, same(a, A(1)), held[0] is a, held[1] is a, held[1] == a)
    b = b._replace(n=1)
    print(a is b, a == b)


main()
