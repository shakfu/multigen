"""C681: NamedTuples in lists, dicts and sets, read by name and by position, with methods, defaults and a cycle."""

from typing import NamedTuple


class Node:
    def __init__(self, v: int) -> None:
        self.v = v
        self.row: "Row | None" = None


class Row(NamedTuple):
    """A row."""

    name: str
    items: list[int]
    node: Node
    opt: int | None = None
    note: str | None = None


class Pt(NamedTuple):
    x: float
    y: float = -1.5

    def __add__(self, other: "Pt") -> "Pt":
        return Pt(self.x + other.x, self.y + other.y)

    def __str__(self) -> str:
        return f"<{self.x},{self.y}>"

    def scaled(self, k: float) -> "Pt":
        return self._replace(x=self.x * k)

    @property
    def norm(self) -> float:
        return self.x * self.x + self.y * self.y

    @staticmethod
    def zero() -> "Pt":
        return Pt(0.0, 0.0)

    @classmethod
    def unit(cls) -> "Pt":
        return cls(1.0, 1.0)


def make(i: int) -> Row:
    return Row(f"r{i}", [i, i + 1], Node(i))


def swap(p: Pt) -> Pt:
    x, y = p
    return Pt(y, x)


def pick(rows: list[Row], name: str) -> Row | None:
    for r in rows:
        if r.name == name:
            return r
    return None


def main() -> None:
    total = 0
    rows: list[Row] = []
    for i in range(3):
        r = make(i)
        rows.append(r)
        total += r.items[0] + r.node.v
        r.node.row = r
    last = rows[-1]
    last.items.append(9)
    print(total, rows[-1].items, last == rows[2], rows[0].name, last[0], last[1][0], last[-1], last[3])
    got = pick(rows, "r1")
    if got is not None:
        name, items, node, *rest = got[0], got[1], got[2], 4, 5
        print(name, items, node.v, rest)
        assert got.node.row is not None
        print(got.node.row.name)
    print(pick(rows, "zz") is None)
    a = Pt(2.0)
    b = a + Pt(1.0, 0.5)
    print(a, b, repr(b), swap(b), a.scaled(3.0), b.norm, Pt.zero(), Pt.unit(), [a, b])
    print(a == (2.0, -1.5), (2.0, -1.5) == a, a != (2.0, 1.0), a < b, a in [b, a], max(a, b), min([a, b]))
    print(sum(a), max(a), 2.0 in a, len(a), list(a), sorted(b), Pt._fields, a._asdict())
    for v in a:
        print(v)
    d: dict[Pt, list[Pt]] = {}
    for p in [a, b, a]:
        d.setdefault(p, []).append(p)
    print(d, len({a, b, a}))
    for x, y in [a, b]:
        print(x, y)
    for i, (x, y) in enumerate([a, b]):
        print(i, x, y)
    for i, p in enumerate([a, b]):
        print(i, p.x)
    f, *g = a
    print(f, g)
    m = {int(q.x): q for q in [a, b]}
    print(m)
    pairs = [(p.x, p) for p in [b, a]]
    pairs.sort()
    print(pairs)
    n = last._replace(name="new", opt=4)
    n.items.append(1)
    print(n.name, n.opt, last.items is n.items, last.opt)


main()
