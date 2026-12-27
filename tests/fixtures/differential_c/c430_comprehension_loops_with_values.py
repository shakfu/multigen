"""Several `for` clauses over None, enums, sets whose order cannot show, sort keys and trees; and at module level."""

from enum import Enum, IntEnum


class C(Enum):
    A = "a"
    B = "b"


class L(IntEnum):
    X = 1
    Y = 2


def enums() -> None:
    print([(c.value, l) for c in C for l in L], sum(l for c in C for l in L), [c for c in C for _ in range(2)])


class N:
    def __init__(self, v: int, k: "list[N]") -> None:
        self.v = v
        self.k = k


def optional() -> None:
    d: dict[str, int | None] = {"a": 1, "b": None}
    print([k * v for i in range(2) for k, v in d.items() if v is not None], [v for v in d.values() for _ in range(2)])
    r = N(1, [N(2, []), N(3, [N(4, [])])])
    print([g.v for c in r.k for g in c.k], [c for c in r.k for _ in range(2)][0].v)
    ks = [g for c in r.k for g in c.k]
    r.k.clear()
    print(ks[0].v)


def sets() -> None:
    s = {1, 2}
    t = {"a", "b"}
    print(
        sum(x + y for x in [1, 2] for y in s),
        len([0 for x in s for y in t]),
        any(x > y for x in s for y in s),
        len({x + y for x in s for y in s}),
        sorted(a + b for a in t for b in t),
    )


def keys() -> None:
    xs = [3, 1]
    print(
        sorted((a - b for a in xs for b in xs), key=lambda v: -v),
        max((a * b for a in xs for b in xs)),
        min([a + b for a in xs for b in xs], key=abs),
    )
    print(
        list(a for a in xs for b in xs), set(a for a in xs for b in xs) == {1, 3}, dict((a, b) for a in xs for b in xs)
    )


def nested() -> None:
    y = [1, 2]
    print([x + v for x in range(3) for v in [z for z in y if z > 1]], [x for x in y for x in range(x)])


print([a * b for a in range(3) for b in range(3) if a != b])
n = 3


def f() -> list[int]:
    return [i + j + n for i in range(n) for j in range(n)]


print(f(), {a: b for a in "xy" for b in range(2)})
m: list[list[int]] = [[i * j for j in range(3)] for i in range(3)]
print(sum(v for r in m for v in r), max((v, r) for r in range(3) for v in m[r]))
for p in [(a, b) for a in range(2) for b in range(2)]:
    print(p)

enums()
optional()
sets()
keys()
nested()
