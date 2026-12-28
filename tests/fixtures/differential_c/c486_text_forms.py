"""C486: formatting beside other features."""

from dataclasses import dataclass
from enum import Enum

ROW = "%-8s|%6.2f|%3d%%"
CELL: str = "{:>{}}"


class Color(Enum):
    RED = 1


class P:
    def __init__(self, n: int) -> None:
        self.n = n
        self.name = "p"

    def __str__(self) -> str:
        return "P%d" % self.n

    def __repr__(self) -> str:
        return "P({!r})".format(self.n)


class Q:
    def __init__(self) -> None:
        self.k = 0

    def next(self) -> int:
        self.k += 1
        return self.k


def half(n: int) -> float:
    return round(n / 3, 2)


def share(a: int, b: int) -> tuple[int, int]:
    return divmod(a, b)


def main() -> None:
    p = P(4)
    q = Q()
    print(ROW % ("ab", 2.5, 7))
    print(CELL.format("x", 5), CELL.format(3, 4))
    print("%s %r" % (p, p), f"{p!r} {p!s:>5}|{p}", "{0.n} {0.name}".format(p), "%s" % p)
    print("%d %d" % (q.next(), q.next()), "{} {}".format(q.next(), q.next()))
    print(divmod(q.next() * 10, q.next()), share(-7, 2))
    a, b = divmod(q.next() + 17, 5)
    print(a, b)
    x = round(2.675, 2)
    y = round(1234, -2)
    print(x + 1, y + 1, half(10), round(half(10), 1))
    print([hex(n) for n in range(14, 18)], ["%02d" % n for n in [1, 22]])
    print([divmod(n, 3) for n in [5, 7]])
    print(", ".join("{}={:.1f}".format(k, v) for k, v in {"a": 1.25, "b": 2.0}.items()))
    try:
        raise ValueError("bad %s at %d" % ("x", 3))
    except ValueError as e:
        print("%s" % e, "{}".format(e), f"{e!s:>12}|")
    for i, w in enumerate([3, 6]):
        print(f"{i:>{w}}|{i + 1.5:{w + 4}.{i + 1}f}|{'ab':^{w}}|")
    s: str | None = None
    print("%s" % s, "{}".format(s), f"{Color.RED}", "%s" % Color.RED, "{!r}".format(Color.RED))
    total = 1234567.891
    print(f"{total:,.2f} {total:>15,.1f} {total=:.1f} {-5:+d} {5:+d} {5: d}")
    print("%(a)s-%(b)03d" % {"a": "k", "b": 5}, "100%%" % (), "{{}}".format())
    print("%d" % 3.99, "%d" % -3.99, "%i" % True, "%x" % 255, "%.3s|" % "abcdef", "%5s|%-5s|" % ("é", "é"))
    print(pow(2, 10), pow(2.0, 3), pow(2, -1), pow(3, 4, 5), pow(3, -1, 11))
    print(f"{'q'!r}", f"{1.0!r}", f"{[1.5]!r}", f"{ {'a': 1}!r}", repr("a\n") + "%r" % "it's")


main()
