"""C514: repr of nested dataclasses, cycles, repr=False and compare=False."""

from dataclasses import dataclass, field
from enum import Enum


class Color(Enum):
    RED = 1


@dataclass
class P:
    x: int
    y: float = 2.0


@dataclass
class Q:
    p: P
    name: str
    c: Color
    ok: bool
    ps: list[P] = field(default_factory=list)
    d: dict[str, P] = field(default_factory=dict)
    m: int | None = None
    o: P | None = None
    t: tuple[int, str] = (1, "a")
    xs: list[list[int]] = field(default_factory=list)


@dataclass
class Node:
    v: int
    next: "Node | None" = None
    kids: list["Node"] = field(default_factory=list)


@dataclass
class Base:
    a: int


@dataclass
class Sub(Base):
    b: str


@dataclass(repr=False)
class H:
    a: int

    def __str__(self) -> str:
        return "H!"


@dataclass
class E0:
    pass


@dataclass
class Secret:
    user: str
    pw: str = field(default="", repr=False)
    n: int = field(default=0, compare=False)


def main() -> None:
    p = P(1)
    print(p, str(p), repr(p), f"{p} {p!r}")
    q = Q(p, "it's", Color.RED, True)
    print(q)
    q.ps.append(P(3, 4.5))
    q.d["k"] = p
    q.m = 4
    q.o = p
    q.xs = [[1], [2, 3]]
    print(q)
    n = Node(1, Node(2))
    print(n)
    n.next = n
    n.kids.append(n)
    print(n)
    bs: list[Base] = [Base(1), Sub(2, "z")]
    print(bs, bs[1], Sub(3, "w"))
    print(H(1), E0(), [E0()], {"a": E0()}, (P(1), 2))
    print(Secret("u", "p", 3), Secret("u", "p", 3) == Secret("u", "p", 4), Secret("u", "x") == Secret("u", "p"))
    print(P(1) == P(1), P(1) in [P(2), P(1)], [P(1)] == [P(1)], P(1) != P(2))
    q2 = Q(P(1), "it's", Color.RED, True, m=4, o=P(1), ps=[P(3, 4.5)])
    q2.xs = [[1], [2, 3]]
    x: P | None = None
    print(x)
    x = p
    print(x)


if __name__ == "__main__":
    main()
