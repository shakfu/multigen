"""C508: the generated __repr__, __eq__ and order of dataclasses with fields of every kind."""

from dataclasses import dataclass, field
from enum import Enum


class C(Enum):
    R = 1
    G = 2


@dataclass
class Inner:
    c: C
    t: tuple[int, str]
    x: float = 1.0
    o: "int | None" = None


@dataclass
class Outer:
    name: str
    inner: Inner
    many: list[Inner] = field(default_factory=list)
    by: dict[str, Inner] = field(default_factory=dict, compare=False)
    parent: "Outer | None" = field(default=None, repr=False)
    flag: bool = True
    secret: str = field(default="s", repr=False, compare=False)


@dataclass(order=True)
class Item:
    sort: int = field(init=False, repr=False)
    pri: int
    name: str = field(compare=False)

    def __post_init__(self) -> None:
        self.sort = -self.pri


@dataclass
class Empty:
    pass


@dataclass
class Base:
    a: int


@dataclass
class Sub(Base):
    b: str = "q'uote"

    def __str__(self) -> str:
        return f"<{self.a}>"


def main() -> None:
    i = Inner(C.R, (1, "a"))
    o = Outer("top", i, [i, Inner(C.G, (2, "b\n"), 2.5, 7)], {"k": i})
    p = Outer("kid", Inner(C.G, (0, "")), parent=o)
    print(o)
    print(p, [p.inner], f"{p.inner}", str(p.inner) == repr(p.inner))
    print(o == Outer("top", i), i == Inner(C.R, (1, "a")), o.inner is i)
    items = [Item(3, "c"), Item(1, "a"), Item(2, "b")]
    print(sorted(items), items[0] < items[1], max(items), min(items).name)
    items.sort()
    print(items, Item(1, "z") == Item(1, "a"))
    print(Empty(), Empty() == Empty(), Sub(1), [Sub(2)], repr(Sub(3, "x")))
    d: dict[str, list[Sub]] = {"a": [Sub(1)], "b": []}
    print(d, (Sub(1), 2))


if __name__ == "__main__":
    main()
