# Dead objects of one size share their memory: a new one shows nothing of the old.
from typing import NamedTuple


class Pair(NamedTuple):
    x: int
    name: str


class Slot:
    def __init__(self, early: bool) -> None:
        self.next: Slot | None = None
        if early:
            raise ValueError("early")
        self.tag: str = "slot"


class Shape:
    def __init__(self, n: int) -> None:
        self.n: int = n

    def area(self) -> int:
        return self.n


class Box(Shape):
    def __init__(self, n: int, m: int) -> None:
        super().__init__(n)
        self.m: int = m
        self.notes: list[str] = [str(n)]

    def area(self) -> int:
        return self.n * self.m


class Wide:
    def __init__(self, a: float) -> None:
        self.a: float = a
        self.b: float = a + 1.0
        self.c: float = a + 2.0
        self.d: float = a + 3.0


def shape(i: int) -> Shape:
    if i % 3 == 0:
        return Shape(i)
    return Box(i, i + 1)


def maybe(i: int) -> int | None:
    return None if i % 2 else i


def churn(i: int) -> int:
    total: int = 0
    pair: Pair = Pair(i, "p" + str(i))
    slot: Slot = Slot(False)
    slot.next = Slot(False)
    if i % 4 == 0:
        slot.next.next = slot
    try:
        Slot(True)
    except ValueError as e:
        total += len(str(e))
    total += pair.x + len(pair.name) + shape(i).area()
    found: int | None = maybe(i)
    if found is not None:
        total += found
    wide: Wide = Wide(float(i))
    total += int(wide.d)
    counts: dict[str, int] = {pair.name: i}
    seen: set[int] = {i, 1}
    rows: list[list[int]] = [[i], []]
    return total + len(counts) + len(seen) + len(rows[1])


def main() -> None:
    kept: list[Shape] = []
    total: int = 0
    for i in range(3000):
        total += churn(i)
        kept.append(shape(i))
        if len(kept) > 5:
            kept.pop(i % 5)
    print(total)
    print([s.area() for s in kept])
    empty: Slot = Slot(False)
    print(empty.next is None, empty.tag)


if __name__ == "__main__":
    main()
