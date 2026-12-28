"""C599: tuples and dataclasses as keys and elements inside nested containers."""

from dataclasses import dataclass


@dataclass(frozen=True)
class Pt:
    x: int
    y: int


class Shape:
    def __init__(self, n: int) -> None:
        self.n = n

    def area(self) -> int:
        return 0


class Sq(Shape):
    def area(self) -> int:
        return self.n * self.n


def main() -> None:
    g: dict[Pt, dict[Pt, int]] = {Pt(0, 0): {Pt(1, 1): 5}}
    g[Pt(0, 0)][Pt(2, 2)] = 7
    g.setdefault(Pt(9, 9), {})[Pt(0, 0)] = 1
    print(g, g[Pt(0, 0)][Pt(1, 1)], Pt(2, 2) in g[Pt(0, 0)], g == {Pt(0, 0): {}, Pt(9, 9): {}})
    adj: dict[tuple[int, int], set[tuple[int, int]]] = {}
    for a, b in [((0, 0), (0, 1)), ((0, 0), (1, 0)), ((1, 1), (0, 1))]:
        adj.setdefault(a, set()).add(b)
    print({k: sorted(v) for k, v in adj.items()}, (0, 1) in adj[(0, 0)], (0, 1) in adj[1, 1])
    sh: dict[str, dict[str, Shape]] = {"a": {"s": Sq(3), "t": Shape(1)}, "b": {}}
    sh["b"]["u"] = Sq(5)
    print(sum(s.area() for row in sh.values() for s in row.values()), sh["b"]["u"].area())
    m: dict[str, list[dict[str, Shape]]] = {"l": [{"q": Sq(2)}]}
    m["l"].append({"w": Sq(4)})
    m["l"][0]["q"].n = 6
    print(m["l"][1]["w"].area(), m["l"][0]["q"].area(), len(m["l"]))
    pts: dict[str, set[Pt]] = {"a": {Pt(1, 2)}}
    pts["a"].add(Pt(1, 2))
    print(pts["a"] == {Pt(1, 2)}, len(pts["a"]), pts == {"a": {Pt(1, 2)}})
    o: dict[str, dict[str, Shape | None]] = {"a": {"n": None, "s": Sq(2)}}
    x = o["a"]["s"]
    if x is not None:
        print(x.area(), o["a"]["n"] is None)


if __name__ == "__main__":
    main()
