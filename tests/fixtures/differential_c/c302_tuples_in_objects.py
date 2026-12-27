"""C302: tuples in fields, None in place of a tuple."""

from dataclasses import dataclass, field
import math


class Point:
    def __init__(self, x: int, y: int) -> None:
        self.x: int = x
        self.y: int = y
        self.pos: tuple[int, int] = (x, y)

    def both(self) -> tuple[int, int]:
        return (self.x, self.y)

    def move(self, d: tuple[int, int]) -> None:
        dx, dy = d
        self.x, self.y = (self.x + dx, self.y + dy)
        self.pos = self.both()


def case_classes() -> None:
    p = Point(1, 2)
    p.move((3, 4))
    print(p.both(), p.pos, p.pos[0])
    pairs: list[tuple[Point, int]] = [(p, 1), (Point(8, 9), 2)]
    for q, n in pairs:
        print(q.x, n)
    pairs[0][0].move((1, 1))
    best = sorted(pairs, key=lambda t: -t[1])
    print(p.pos, best[0][1])


class Node:
    def __init__(self, n: int) -> None:
        self.n: int = n
        self.edges: list[tuple[Node, int]] = []


def case_selfref() -> None:
    a, b = (Node(1), Node(2))
    a.edges.append((b, 5))
    b.edges.append((a, 7))
    for m, w in a.edges:
        print(m.n, w)
    print(a.edges[0][0].edges[0][0].n)
    total = 0
    for m, w in b.edges:
        total += w * m.n
    print(total)


@dataclass
class R:
    name: str
    span: tuple[int, int]
    log: list[tuple[str, int]] = field(default_factory=list)
    size: tuple[int, int] = (0, 0)


def case_fields() -> None:
    r = R("a", (1, 5))
    r.log.append(("x", 1))
    r.span = (r.span[0], 9)
    print(r.span, r.log, r.size, r.name)
    r.size = r.span
    lo, hi = r.size
    print(hi - lo, len(r.span), sum(r.span))


def find(xs: list[tuple[str, int]], k: str) -> tuple[str, int] | None:
    for p in xs:
        if p[0] == k:
            return p
    return None


def half(t: tuple[int | None, str]) -> int:
    n, s = t
    return len(s) if n is None else n


def case_opt() -> None:
    xs = [("a", 1), ("b", 2)]
    r = find(xs, "b")
    if r:
        print(r, r[1])
    r = find(xs, "zz")
    print(r)
    if r is None:
        r = ("n", 0)
    k, v = r
    print(k, v, half((None, "abc")), half((4, "")))
    t: tuple[int | None, str] = (None, "x")
    print(t, t == (None, "x"), t == (0, "x"))


def f(n: int) -> tuple[int, str] | None:
    return (n, "x") if n > 0 else None


def case_tupopt() -> None:
    for i in range(3):
        t = f(i)
        if t is not None:
            a, b = t
            print(a, b)
        else:
            print("none", t)
    t = f(0)
    try:
        a, b = t
    except TypeError as e:
        print(e)
    print(f(2) == (2, "x"), f(0) == f(0), f(0) is None)


@dataclass
class RLibfields:
    log: int
    index: int = 2
    y0: list[int] = field(default_factory=list)


class S:
    def __init__(self, log: int) -> None:
        self.log: int = log


def f_libfields(log: int) -> int:
    return log + 1


def case_libfields() -> None:
    r = RLibfields(log=4)
    r.log += 1
    r.y0.append(r.index)
    xs = [5, 2]
    print(r.log, r.y0, xs.index(2), math.log(1.0), S(3).log, f_libfields(log=2))


def main() -> None:
    case_classes()
    case_selfref()
    case_fields()
    case_opt()
    case_tupopt()
    case_libfields()


if __name__ == "__main__":
    main()
