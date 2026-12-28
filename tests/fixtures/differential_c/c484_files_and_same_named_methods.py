"""C484: file parameters beside methods of the same name, inherited constructors, tuples and None."""

import sys
from typing import TextIO


class Base:
    def __init__(self, f: TextIO) -> None:
        self.t = f.readline().strip()

    def load(self, f: TextIO) -> tuple[int, str]:
        return len(f.readline()), self.t


class Sub(Base):
    def __init__(self, f: TextIO, n: int) -> None:
        super().__init__(f)
        self.n = n


class Direct(Base):
    def __init__(self, f: TextIO) -> None:
        Base.__init__(self, f)


class Other:
    def __init__(self, n: int) -> None:
        self.n = n

    def load(self, path: str) -> int:
        with open(path) as f:
            return len(f.read())

    def size(self) -> int:
        return self.n


def first(f: TextIO) -> tuple[str, int]:
    s = f.readline().strip()
    return s, len(s)


def maybe(f: TextIO) -> int | None:
    s = f.readline().strip()
    if s == "":
        return None
    return int(s)


def table(f: TextIO) -> dict[str, list[int]]:
    d: dict[str, list[int]] = {}
    for line in f:
        k, *rest = line.split()
        d.setdefault(k, []).append(len(rest))
    return d


def show(d: dict[str, list[int]], out: TextIO = sys.stdout) -> None:
    for k, v in d.items():
        print(k, v, file=out)


def main() -> None:
    with open("c484.txt", "w") as f:
        f.write("t\nu\nv v\n5\n\nab c d\nab e\nq r s t\n")
    with open("c484.txt") as f:
        b = Sub(f, 3)
        n, t = b.load(f)
        print(n, t, b.n)
        s, k = first(f)
        print(s, k, maybe(f), maybe(f))
        show(table(f))
    with open("c484.txt") as f:
        print(Direct(f).t, Other(2).load("c484.txt"), Other(4).size())


main()
