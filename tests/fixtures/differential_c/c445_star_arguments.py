"""C445: `*` in calls, displays and print(), with lists, tuples and calls, in order."""

from typing import Iterator


class P:
    def __init__(self, x: int, y: int) -> None:
        self.x = x
        self.y = y

    def move(self, dx: int, dy: int, *, scale: int = 1) -> "P":
        return P(self.x + dx * scale, self.y + dy * scale)

    @staticmethod
    def many(*ps: "P") -> int:
        return sum([p.x for p in ps])

    def show(self, *tags: str, sep: str = ",") -> str:
        return f"{self.x},{self.y} {sep.join(tags)}"


class Q(P):
    def __init__(self, *vals: int, name: str) -> None:
        super().__init__(*vals)
        self.name = name


def nums(line: str) -> list[int]:
    print("nums")
    return [int(w) for w in line.split()]


def note(n: int) -> int:
    print("note", n)
    return n


def add(a: int, b: int, c: int = 5) -> int:
    return a + b * c


def pair() -> tuple[int, int]:
    print("pair")
    return 3, 4


def first(a: str, *rest: str) -> str:
    out = a
    if rest:
        out += rest[0] + str(len(rest))
    for i, r in enumerate(rest):
        out += f"{i}{r}"
    return out


def outer(*xs: int) -> int:
    return inner(*xs) + inner(1, *xs[1:])


def inner(*ys: int) -> int:
    return sum(ys) * 10 + len(ys)


def big(*xs: int, limit: int = 3) -> list[int]:
    return [x for x in xs if x > limit]


def main() -> None:
    p = P(*nums("1 2"))
    print(p.x, p.y, add(*pair()), add(note(1), *pair()), add(*(1, 2), c=note(3)))
    q = p.move(*pair(), scale=2)
    print(q.x, q.y, P.many(p, q), P.many(), P.many(*[p, q, q]), p.many(q))
    print(q.show("a", "b"), q.show(*["x", "y"], "z", sep="-"), q.show())
    z = Q(7, 8, name="q")
    print(z.x, z.y, z.name)
    words = "one two three".split()
    print(first(*words), first("s", *words), first("s"))
    print(outer(1, 2, 3), big(*nums("1 5 9"), 4, limit=note(4)), big(*range(6)))
    print(*nums("4 5"), sep=", ")
    print("a", *words, 1.5, True, sep="|", end="!\n")
    print(*[x * 2 for x in [1, 2]], *words)

    ys = [*nums("7"), *big(8, 9), 0]
    print(ys, [*ys], sorted({*ys, 1}))
    try:
        P(*nums("1 2 3"))
    except TypeError:
        print("type error")
    try:
        first(*[w for w in words if w == "none"])
    except TypeError:
        print("type error")
    try:
        Q(1, 2, 3, name="x")
    except TypeError:
        print("type error")


main()
