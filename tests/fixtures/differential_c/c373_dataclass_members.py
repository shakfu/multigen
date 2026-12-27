"""C373: ClassVar, class methods and properties of a dataclass."""

from dataclasses import dataclass
from typing import ClassVar


@dataclass
class P:
    x: int
    y: int
    origin_name: ClassVar[str] = "o"
    made: ClassVar[int] = 0
    unit = 7

    @property
    def total(self) -> int:
        return self.x + self.y + self.unit

    @staticmethod
    def zero() -> "P":
        P.made += 1
        return P(0, 0)

    @classmethod
    def parse(cls, s: str) -> "P":
        a, b = s.split(",")
        return cls(int(a), int(b))


def main() -> None:
    p = P.parse("3,4")
    print(p.total, P.zero().total, P.zero() == P(0, 0), P.made, P.origin_name, p.origin_name)


if __name__ == "__main__":
    main()
