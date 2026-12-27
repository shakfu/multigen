"""C358: a function named make_Point or Point_new is not the class's constructor; a dataclass may have no fields."""

from dataclasses import dataclass


@dataclass
class Point:
    x: int


@dataclass
class Empty:
    pass


def make_Point(n: int) -> Point:
    return Point(n + 1)


def Point_new(n: int) -> int:
    return n


def main() -> None:
    print(make_Point(1).x, Point_new(5))
    print(Empty() == Empty())


if __name__ == "__main__":
    main()
