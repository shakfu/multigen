"""C686: nested NamedTuples taken apart by position."""

from typing import NamedTuple


class In(NamedTuple):
    a: int
    b: str


class Out(NamedTuple):
    i: In
    m: dict[str, In]
    t: tuple[In, int]


o = Out(In(1, "x"), {"k": In(2, "y")}, (In(3, "z"), 4))
(a, b), m, (t, n) = o
print(a, b, m, t, n, o[0][1], o[2][0].b, o.m["k"][0], o)
print([a for (a, b), m, t in [o]], o == Out(In(1, "x"), {"k": In(2, "y")}, (In(3, "z"), 4)))
