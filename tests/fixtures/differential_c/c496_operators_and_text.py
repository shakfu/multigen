"""C496: operators, __bool__, __len__ and __iter__ of a class, and a dataclass that holds instances."""

from dataclasses import dataclass, field
from typing import Iterator, Optional


class Money:
    def __init__(self, cents: int) -> None:
        self.cents = cents

    def __add__(self, o: "Money") -> "Money":
        if o.cents < 0:
            raise ValueError("negative")
        return Money(self.cents + o.cents)

    def __sub__(self, o: "Money") -> "Money":
        return Money(self.cents - o.cents)

    def __neg__(self) -> "Money":
        return Money(-self.cents)

    def __eq__(self, o: object) -> bool:
        return isinstance(o, Money) and self.cents == o.cents

    def __lt__(self, o: "Money") -> bool:
        return self.cents < o.cents

    def __bool__(self) -> bool:
        return self.cents != 0

    def __str__(self) -> str:
        return f"${self.cents // 100}.{self.cents % 100:02d}"

    def __repr__(self) -> str:
        return f"Money({self.cents})"


ZERO = Money(0)


@dataclass
class Line:
    """One line."""

    what: str
    price: Money
    qty: int = 1
    tags: list[str] = field(default_factory=list)

    def total(self) -> Money:
        t = ZERO
        for _ in range(self.qty):
            t += self.price
        return t


@dataclass
class Bill:
    lines: list[Line] = field(default_factory=list)
    note: Optional[str] = None

    def __len__(self) -> int:
        return len(self.lines)

    def __getitem__(self, i: int) -> Line:
        return self.lines[i]

    def __iter__(self) -> Iterator[Line]:
        return iter(self.lines)

    def __contains__(self, what: str) -> bool:
        return any(x.what == what for x in self.lines)

    def __iadd__(self, x: Line) -> "Bill":
        self.lines.append(x)
        return self


def add_all(xs: list[Money]) -> Money:
    t = Money(0)
    for x in xs:
        try:
            t = t + x
        except ValueError as e:
            print("skip", x, e)
        finally:
            t = t - Money(1)
    return t


def main() -> None:
    b = Bill()
    print(bool(b), len(b), b)
    b += Line("tea", Money(250), 2)
    b += Line("cake", Money(375), tags=["sweet"])
    print(len(b), "tea" in b, "pie" in b, b[1].total(), b[0].total())
    print(b)
    for ln in b:
        print(ln.what, ln.total(), f"{ln.total()}", repr(ln.price))
    print(add_all([Money(5), Money(-3), Money(7)]), -Money(5))
    best = max(b.lines[i].total() for i in range(len(b)))
    print(best, best == Money(500), ZERO, not ZERO)
    print(sorted([Money(3), Money(1), Money(2)]), min(Money(4), Money(2)))
    n = 0
    m = Money(3)
    while m:
        m = m - Money(1)
        n += 1
    print(n, [Money(1), Money(2)] == [Money(1), Money(2)], Money(2) in [Money(1), Money(2)])
    s = "x" if m else "y"
    k = m or Money(9)
    k2 = Money(1) and Money(8)
    print(s, k, k2)
    print(b.lines[0] == Line("tea", Money(250), 2), b.lines[0] != b.lines[1])


if __name__ == "__main__":
    main()
