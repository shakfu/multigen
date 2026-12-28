"""C469: methods and constructors that take files."""

import sys
import typing
from typing import IO


class Table:
    def __init__(self, f: typing.TextIO) -> None:
        self.head = f.readline().strip()
        self.rows = 0
        self.load(f)

    def load(self, f: "IO[str]") -> None:
        for line in f:
            self.rows += 1

    def show(self, out: IO[str]) -> None:
        print(self.head, self.rows, file=out)

    @staticmethod
    def rule(out: IO[str]) -> None:
        out.write("=" * 5 + "\n")


class Shape:
    def draw(self, out: IO[str]) -> None:
        pass


class Square(Shape):
    def draw(self, out: IO[str]) -> None:
        print("square", file=out)


class Dot(Shape):
    def __init__(self) -> None:
        self.n = 3

    def draw(self, out: IO[str]) -> None:
        super().draw(out)
        out.write("." * self.n + "\n")


def all_of(shapes: list[Shape], out: IO[str]) -> None:
    for s in shapes:
        s.draw(out)


def main() -> None:
    with open("c469.txt", "w") as f:
        f.write("h\n1\n2\n")
    with open("c469.txt", "r") as f:
        t = Table(f)
    t.show(sys.stdout)
    Table.rule(sys.stdout)
    t.rule(out=sys.stdout)
    all_of([Square(), Dot(), Shape()], sys.stdout)


main()
