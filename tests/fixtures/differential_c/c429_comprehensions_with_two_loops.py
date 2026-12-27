"""Comprehensions with several `for` clauses: lists, sets, dicts, any() and all()."""


class Team:
    def __init__(self, name: str, members: list[str]) -> None:
        self.name = name
        self.members = members


def f(name: str, n: int) -> int:
    print("run", name, n)
    return n


def pairs(n: int) -> list[tuple[int, int]]:
    return [(a, b) for a in range(n) for b in range(a, n) if a != b]


def primes(n: int) -> list[int]:
    composite = {m for p in range(2, n) for m in range(p * p, n, p)}
    return [p for p in range(2, n) if p not in composite]


def main() -> None:
    xs = [1, 2, 3]
    grid: list[list[int]] = [[1, 2], [], [3, 4, 5]]
    words = ["ab", "c", ""]
    print([x * y for x in xs for y in xs])
    print([v for row in grid for v in row], [v for row in grid if len(row) > 2 for v in row if v % 2])
    print([(x, w) for x in xs for w in words if len(w) < x], pairs(3), primes(30))
    print([c + d for w in words for c in w for d in "xy"])
    print({x * 10 + y: x - y for x in xs for y in range(x)})
    print(sorted({x + y for x in xs for y in xs}), sum(x * y for x in xs for y in range(x)))
    print([[x * y for y in xs if y > 1] for x in range(2)], [z for x in range(2) for z in [x * y for y in xs]])
    teams = [Team("red", ["ann", "bob"]), Team("blue", ["cy"])]
    print([t.name + ":" + m for t in teams for m in t.members], ", ".join(m for t in teams for m in t.members))
    scores = {"a": [1, 2], "b": [3]}
    print([(k, v) for k, vs in scores.items() for v in vs], [k * v for v, k in enumerate(words) for _ in range(2)])
    print([i * v for i, row in enumerate(grid) for v in row], [a + b for a, b in zip(xs, xs) for _ in range(a)])
    print([(i, a, b) for a in xs for i, b in enumerate(words) if i < a], [a for a, b in pairs(3) for a in range(b)])
    print(any(f("any", x * y) == 2 for x in range(1, 4) for y in range(1, 4)), any(v > 9 for r in grid for v in r))
    print(all(f("all", x + y) < 3 for x in xs for y in xs), all(v > 0 for r in grid for v in r))
    print([f("x", x) + f("y", y) for x in range(f("n", 2)) for y in range(f("m", x + 1))])
    print([n + y for x in xs if (n := x * x) > 1 for y in range(n) if y > 6], n)
    print([(x, y, z) for x in range(1, 20) for y in range(x, 20) for z in range(y, 20) if x * x + y * y == z * z])
    try:
        print([10 // (x - y) for x in xs for y in xs])
    except ZeroDivisionError:
        print("zero")
    x = 5
    print([x for x in range(x) for x in range(x)], x)
    print(
        max(a * b for a in xs for b in xs if a != b),
        len([0 for a in xs for b in words]),
        min(v for r in grid for v in r),
    )


if __name__ == "__main__":
    main()
