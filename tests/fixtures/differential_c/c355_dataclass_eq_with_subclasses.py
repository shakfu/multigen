"""C355: == of dataclasses compares their classes too."""

from dataclasses import dataclass


@dataclass
class A:
    x: int


@dataclass
class B(A):
    y: int = 0


def main() -> None:
    print(A(1) == A(1))
    print(A(1) == B(1))


if __name__ == "__main__":
    main()
