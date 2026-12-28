"""C692: elements read by position, compared by a class's own order and called for their methods."""

from dataclasses import dataclass
from typing import NamedTuple


@dataclass(order=True)
class Version:
    major: int
    minor: int = 0

    def bumped(self) -> "Version":
        return Version(self.major, self.minor + 1)


class Pt(NamedTuple):
    x: int
    y: int = 2


class Row(NamedTuple):
    name: str
    at: Pt
    version: Version


def main() -> None:
    a, b = Row("a", Pt(1), Version(1)), Row("b", Pt(0, 9), Version(1, 4))
    pair = (a, Version(2))
    print(a[1] < b[1], a[1] <= a.at._replace(y=1), a[2] < b[2], pair[1] > a[2], pair[0][1] == (1, 2))
    print(pair[0]._replace(name="c"), pair[0][2].bumped(), pair[1].bumped() > pair[1], a < b, pair[0] is a)


main()
