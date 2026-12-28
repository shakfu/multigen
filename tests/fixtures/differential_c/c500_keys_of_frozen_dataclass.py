"""C500: frozen dataclasses as keys, one within another, and compare=False."""

from dataclasses import dataclass, field


@dataclass(frozen=True)
class P:
    """A point."""

    x: int
    y: int
    label: str = field(default="", compare=False)


@dataclass(frozen=True)
class Edge:
    a: P
    b: P
    w: float = 0.0


def main() -> None:
    grid: dict[P, str] = {}
    for i in range(4):
        for j in range(4):
            grid[P(i, j, f"{i}{j}")] = "#" if (i + j) % 3 == 0 else "."
    print(len(grid), grid[P(1, 2)], grid.get(P(9, 9), "?"), P(3, 3) in grid)
    s = {Edge(P(0, 0), P(0, 1)), Edge(P(0, 0), P(0, 1)), Edge(P(0, 0), P(0, 1), 1.5)}
    print(len(s), Edge(P(0, 0), P(0, 1), 1.5) in s)
    s.discard(Edge(P(0, 0), P(0, 1)))
    print(len(s), len(s | {Edge(P(1, 1), P(2, 2))}), s == {Edge(P(0, 0), P(0, 1), 1.5)})
    ks = [k.label for k in grid]
    print(ks[:5])
    del grid[P(0, 0)]
    try:
        print(grid[P(0, 0)])
    except KeyError as e:
        print("KeyError", e)
    vals = sorted(k.x * 10 + k.y for k in s_points(s))
    print(vals)
    print({P(1, 2): 3})


def s_points(s: set[Edge]) -> list[P]:
    return [P(1, 1), P(2, 2)] if len(s) else []


if __name__ == "__main__":
    main()
