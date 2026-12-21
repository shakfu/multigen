"""C168: == on plain instances and `is` on any compare identity; == on dataclasses compares fields."""

from dataclasses import dataclass


class A:
    def __init__(self, n: int) -> None:
        self.n = n


@dataclass
class D:
    x: int


def main() -> int:
    a: A = A(1)
    b: A = a
    c: A = A(1)
    print(a == b, a == c, a != c, a is b, a is not c)
    d: D = D(1)
    e: D = D(1)
    print(d == e, d is e, d is not e, d != D(2))
    return 0


if __name__ == "__main__":
    main()
