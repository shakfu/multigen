"""C691: `_replace` on a call, an element or a field, each run once."""

from typing import NamedTuple


class P(NamedTuple):
    x: int
    y: str
    z: list[int]


def mk(n: int) -> P:
    print("mk", n)
    return P(n, f"s{n}", [n])


class Holder:
    def __init__(self) -> None:
        self.p: P = mk(9)


def last(ps: list[P]) -> P:
    return ps[-1]._replace(y="last")


def main() -> None:
    ps = [mk(1), mk(2)]
    k = 1
    print(mk(3)._replace(x=5), ps[0]._replace(y="b"), ps[k]._replace(x=1, z=ps[0].z), last(ps))
    print(mk(4)._replace(z=[k, k]).z)
    h = Holder()
    h.p = h.p._replace(x=h.p.x + 1)
    print(h.p, [p._replace(x=i) for i, p in enumerate(ps)], P(1, "", [])._replace(y="q").y)
    if ps and ps.pop()._replace(x=7).x == 7:
        print(len(ps))
    while mk(k)._replace(y="w").x < 3:
        k += 1
    print(k, sorted([mk(i)._replace(y=str(-i)) for i in range(3)], key=lambda p: p.y))
    try:
        print(ps[8]._replace(x=1))
    except IndexError as e:
        print(e)


main()
